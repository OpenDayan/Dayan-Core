package rvtng.res

import chisel3._
import chisel3.util._
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}

/** 每个张量核的 Resource 调度器，处理 Context2、Wait 登记和 Resource Produce 完成。
  *
  * Wait 先进入 None-Scheduling Queue，再从固定的物理尾槽补入 Issue Queue。
  * Issue Queue 逐槽 valid 标记，每个表项每拍最多向前搬移一格；空洞用多拍从后
  * 往前回填，不使用贯穿全队的组合压缩链。只有 IQ 有效项参与资源检查和 QoS/年龄
  * 仲裁，issueEntries 可配 1 到 16，默认 16。waitEntries 限制两个队列中尚未发射
  * 的 Wait 总数，默认 64。新补入的表项就绪位先置无效，下一拍再检查。
  *
  * 就绪检查与仲裁之间打拍：Local/Shared 就绪结果存入逐槽寄存器，随表项搬移同步
  * 迁移；资源提交、Local 初始化或共享副本更新后插入一拍停发，重新检查全表。
  * QoS/年龄仲裁用平衡树规约；选中的命令先寄存，再分拍检查和提交本地资源。
  *
  * 本核维护 32 项 Local Resource，以及 32 项 Shared Resource 的状态副本。
  * 事务流水占住发射/提交端口，提交后停发一拍重查；CSR 登记、NSQ 补入及其他 IQ 搬移继续。
  * 涉及共享资源时，经 shared.req 向 ResourceGlobalMgr 发起 Try-Alloc。
  * shared.resp 成功后才更新本地资源、输出 token 并移除 Wait；失败则保留 Wait 等待重试。
  * 共享资源副本仅用于筛选候选项，实际分配由 GlobalMgr 原子裁决。
  *
  * produceReq 按指令顺序送往目标单元的 InstScoreboard，sbComp 只接收 isResource 完成。
  * unitIds 指定完成端口对应的单元编号；物理资源描述符留在本模块，直到对应单元完成。
  * token 接入全局 Produce/Bar[0] 队列，tokenExt 由软件实际弹出 token 时记录的角色提供。
  * LOCAL_RESOURCE_INIT 检查内部未完成项；外部 clear 清表并丢弃旧 Produce 更新。
  * clear 后仍会排空已握手的共享事务，但迟到响应不能恢复已清理的本地状态。
  * error 与 errorAddr 同步寄存，在检测到错误的下一拍报告。
  */
class ResourceLocalScheduler(
  unitIds: Seq[Int] = Seq(2, 3, 1, 4),
  waitEntries: Int = 64,
  issueEntries: Int = 16,
  produceDepth: Int = 32,
  tokenEntries: Int = 32
) extends Module {
  require(unitIds.distinct.size == unitIds.size)
  require(unitIds.forall(id => id > 0 && id < 16))
  require(waitEntries > 0 && waitEntries <= 64)
  require(issueEntries > 0 && issueEntries <= 16 && issueEntries <= waitEntries)
  require(produceDepth > 0)
  require(tokenEntries > 0)
  private val issueIndexWidth = math.max(1, log2Ceil(issueEntries))

  val io = IO(new Bundle {
    val instReq = Flipped(Decoupled(new TensorInst))
    val instResp = Decoupled(new TensorResp)
    val produceReq = Decoupled(new TensorInst)
    val sbComp = Vec(unitIds.size, Flipped(Decoupled(new ScoreboardComp)))
    val token = Decoupled(new ResourceToken)
    val tokenExt = Input(UInt(2.W))
    val shared = new ShareResourcePort
    val clear = Input(Bool())
    val busy = Output(Bool())
    val error = Output(Bool())
    val errorAddr = Output(UInt(10.W))
  })

  // Local 表是本核的完整状态；Shared 副本不保存计数器，也不能直接授权共享资源分配。
  private val local = Module(new ResourceTable)
  private val shared = RegInit(0.U.asTypeOf(new ResourceSnapshot))

  // TCSR 暂存逻辑资源窗口和下一条 Wait/Produce 的掩码，在指令被接受时快照。
  private val context = RegInit(ResourceTcsr.defaultContext.U(22.W))
  private val waitFree = RegInit(0.U(64.W))
  private val waitReady = RegInit(0.U(64.W))
  private val waitQos = RegInit(0.S(3.W))
  private val waitPhase = RegInit(0.U(64.W))
  private val consumeReady = RegInit(0.U(64.W))

  // 两级 Wait 队列共享 waitEntries 个登记额度。None-Scheduling Queue 仅排队，
  // 不检查依赖；Issue Queue 逐槽 valid，新项始终从物理尾槽进入。
  private val waitCount = RegInit(0.U(log2Ceil(waitEntries + 1).W))
  private val nonSchedulingQueue = Module(new Queue(new ResourceWait, waitEntries)).io
  private val issueQueue = Reg(Vec(issueEntries, new ResourceWait))
  private val issueValid = RegInit(VecInit(Seq.fill(issueEntries)(false.B)))

  // 逐槽寄存的就绪结果随表项搬移迁移，保证结果始终对应同一表项。
  private val localEligibleReg = RegInit(VecInit(Seq.fill(issueEntries)(false.B)))
  private val eligibleReg = RegInit(VecInit(Seq.fill(issueEntries)(false.B)))
  // 资源提交、初始化或共享副本更新后，旧的检查结果可能过期：停发一拍重查全表。
  private val recheck = RegInit(true.B)

  // 体系结构保证至少容纳 32 个未弹出的 Produce/Wait token，因此 Resource 路径独立提供
  // 32 项出口额度；小容量仅用于模块测试。额度保留到软件从 Produce/Bar[0] 实际弹出。
  private val tokens = Module(new Queue(new Bundle {
    val token = new ResourceToken
    val localMask = UInt(32.W)
  }, tokenEntries, pipe = true)).io
  private val produces = unitIds.map(_ => Module(new Queue(new ResourceProduce, produceDepth)).io)
  private val completionInputs = Wire(Vec(unitIds.size, Decoupled(new ResourceProduce)))
  private val completions = Wire(Decoupled(new ResourceProduce))
  private val completionUnit = WireDefault(0.U(4.W))
  // 即使关闭全部执行单元，Context2 和无依赖 Wait 仍可使用；此时没有 Produce 完成源。
  if (unitIds.nonEmpty) {
    val arb = Module(new RRArbiter(new ResourceProduce, unitIds.size, initLastGrant = true)).io
    arb.in <> completionInputs
    completions <> arb.out
    completionUnit := (if (unitIds.size == 1) unitIds.head.U else VecInit(unitIds.map(_.U(4.W)))(arb.chosen))
  } else {
    completions.valid := false.B
    completions.bits := 0.U.asTypeOf(new ResourceProduce)
  }
  private val responses = Module(new Queue(new TensorResp, 2)).io
  io.token.valid := tokens.deq.valid
  io.token.bits := tokens.deq.bits.token
  tokens.deq.ready := io.token.ready
  io.instResp <> responses.deq

  // 仲裁 -> 命令寄存 -> 本地检查 -> 提交/共享请求。整笔事务保留本地依赖和 token 空位，
  // CSR、NSQ 入队及其他 IQ 项的搬移独立推进。
  private val idle :: checkLocal :: commitLocal :: sendReq :: waitResp :: Nil = Enum(5)
  private val transactionState = RegInit(idle)
  private val transactionBusy = transactionState =/= idle
  private val pendingShared = Reg(new ResourceCommand)
  private val pendingLocal = Reg(new ResourceCommand)
  private val pendingIndex = Reg(UInt(issueIndexWidth.W))
  private val pendingErrorAddr = Reg(UInt(10.W))
  private val pendingLocalRole = Reg(UInt(2.W))
  private val preferWait = RegInit(false.B)
  private val refreshDue = RegInit(false.B)
  private val discardShared = RegInit(false.B)

  // req.fire 只表示请求已被接收；必须等到 resp.fire 才能提交或放弃本地操作。
  io.shared.req.valid := transactionState === sendReq && !io.clear
  io.shared.req.bits := pendingShared
  io.shared.resp.ready := transactionState === waitResp
  when(io.shared.req.fire) { transactionState := waitResp }
  when(io.shared.resp.fire) {
    transactionState := idle
    discardShared := false.B
  }
  private val sharedDone = io.shared.resp.fire && !discardShared && !io.clear
  private val sharedSuccess = sharedDone && io.shared.resp.bits.success
  private val sharedCommit = sharedSuccess && pendingShared.op =/= ResourceOp.snapshot
  private val localCheck = transactionState === checkLocal && !io.clear
  private val localCommit = transactionState === commitLocal && !io.clear
  when(sharedDone) { shared := io.shared.resp.bits.state }

  // clear 取消尚未提交的本地操作和未握手请求；已握手请求仍排空响应，但不能提交旧状态。
  when(io.clear) {
    shared := 0.U.asTypeOf(shared)
    discardShared := transactionState === waitResp && !io.shared.resp.fire
    when(transactionState =/= waitResp) { transactionState := idle }
  }

  // Context2 分别映射 Local/Shared 的逻辑窗口；越界掩码在截断为物理掩码前检查。
  private val localBase = context(4, 0)
  private val localCount = context(10, 5)
  private val sharedBase = context(15, 11)
  private val sharedCount = context(21, 16)
  private val allowed = Cat(
    VecInit.tabulate(32)(i => i.U < sharedCount).asUInt,
    VecInit.tabulate(32)(i => i.U < localCount).asUInt
  )
  private def mapMask(mask: UInt): UInt = Cat(
    (mask(63, 32) << sharedBase)(31, 0),
    (mask(31, 0) << localBase)(31, 0)
  )
  private def validContext(data: UInt): Bool =
    (data(4, 0) +& data(10, 5)) <= 32.U &&
      (data(15, 11) +& data(21, 16)) <= 32.U

  // 解码本模块负责的 TCSR；Resource Produce 的地址低四位选择目标执行单元。
  private val inst = io.instReq.bits.instWord
  private val addr = inst(22, 13)
  private val read = inst(12)
  private val data = io.instReq.bits.rdData
  private val isProduce = ResourceTcsr.isProduce(inst)
  private val unitMatch = unitIds.map(id => addr(3, 0) === id.U)
  private val isWait = addr === ResourceTcsr.waitToken.U
  private val isClear = addr === ResourceTcsr.localClear.U
  private val known = inst(31, 23) === 0.U && inst(6, 0) === "h0b".U &&
    (addr === ResourceTcsr.context.U || isProduce && unitMatch.foldLeft(false.B)(_ || _) ||
      addr >= ResourceTcsr.waitFree.U && addr <= ResourceTcsr.waitPhase.U)

  // READY 输入和选举资源均快照软件期望 phase，并与依赖掩码使用相同的物理映射。
  private val newWait = Wire(new ResourceWait)
  newWait.ready := mapMask(waitReady)
  newWait.free := mapMask(waitFree)
  newWait.qos := waitQos
  newWait.token := data
  newWait.phase := mapMask(waitPhase & waitReady)
  // 合法窗口内的映射不改变置位个数；越界掩码独立报错，无需在桶形移位后再计数。
  private val waitError = ((waitReady | waitFree) & ~allowed).orR ||
    ResourceTable.hasMultipleBits(waitReady & waitFree)

  // Produce 快照消费集合和单个发布资源。0xff 表示仅消费输入，不发布输出。
  private val terminal = data(7, 0) === "hff".U
  private val logicalOutput = Mux(terminal, 0.U(64.W), UIntToOH(data(5, 0), 64))
  private val newProduce = Wire(new ResourceProduce)
  newProduce.consume := mapMask(consumeReady)
  newProduce.publish := mapMask(logicalOutput)
  newProduce.consumers := data(15, 8)
  private val produceError = data(63, 16).orR || Mux(terminal,
    data(15, 8).orR || !consumeReady.orR,
    data(7, 0) >= 64.U || !data(15, 8).orR) ||
    ((logicalOutput | consumeReady) & ~allowed).orR || (logicalOutput & consumeReady).orR
  // 软件初始化检查内部 Wait、Produce 和待输出 token；外部 clear 不受该 CSR 检查限制。
  private val hasProduce = produces.map(_.deq.valid).foldLeft(false.B)(_ || _)
  private val localUsers = RegInit(VecInit(Seq.fill(32)(
    0.U(log2Ceil(waitEntries + tokenEntries + unitIds.size * produceDepth + 1).W))))
  // Produce 进入事务流水后已离开描述符队列，直到提交/失败仍持有本地资源引用。
  private val pendingLocalMask = Mux(transactionBusy && pendingShared.op =/= ResourceOp.snapshot,
    pendingLocal.ready | pendingLocal.free | pendingLocal.publish, 0.U(32.W))
  private val usedLocal = VecInit(localUsers.map(_.orR)).asUInt | pendingLocalMask
  private val clearError = data(63, 32).orR || (data(31, 0) & usedLocal).orR
  private val csrError = !known || (!read && (
    isWait && waitError || isProduce && produceError || isClear && clearError ||
      addr === ResourceTcsr.context.U && !validContext(data) || addr === ResourceTcsr.tokenExt.U))

  // 读请求只占用 CSR 响应队列，Resource Produce 的读操作也不进入执行单元。
  responses.enq.valid := io.instReq.valid && read && !io.clear
  responses.enq.bits.rd := inst(11, 7)
  responses.enq.bits.data := MuxLookup(addr, 0.U)(Seq(
    ResourceTcsr.context.U -> context,
    ResourceTcsr.waitFree.U -> waitFree,
    ResourceTcsr.waitReady.U -> waitReady,
    ResourceTcsr.waitQos.U -> waitQos.asUInt,
    ResourceTcsr.waitPhase.U -> waitPhase,
    ResourceTcsr.consumeReady.U -> consumeReady,
    ResourceTcsr.tokenExt.U -> io.tokenExt
  ))
  // Produce 转发与描述符入队同拍完成；Wait 受总登记额度和排队空间约束。
  io.instReq.ready := Mux(read, responses.enq.ready, true.B)
  io.produceReq.bits := io.instReq.bits
  private val produceSpace = if (unitIds.isEmpty) false.B else Mux1H(unitMatch, produces.map(_.enq.ready))
  io.produceReq.valid := io.instReq.valid && !read &&
    isProduce && !csrError && produceSpace && !io.clear
  when(!read && !csrError) {
    when(isProduce) { io.instReq.ready := produceSpace && io.produceReq.ready }
    when(isWait) {
      io.instReq.ready := waitCount < waitEntries.U && nonSchedulingQueue.enq.ready
    }
    // 合法初始化只涉及无引用资源；与本地提交/共享响应争用表写端口时等待一拍。
    when(isClear) { io.instReq.ready := !localCommit && !sharedCommit }
  }
  when(io.clear) { io.instReq.ready := false.B }

  private val write = io.instReq.fire && !read && !csrError
  private val admitWait = write && isWait
  // 单元完成与描述符逐项对应。clear 只记录旧描述符数量，继续按原顺序排空旧完成，
  // 防止迟到的 Produce 修改 clear 之后重新分配的资源。
  for (i <- unitIds.indices) {
    val discarded = RegInit(0.U(log2Ceil(produceDepth + 1).W))
    when(io.clear) {
      discarded := produces(i).count
    }.elsewhen(io.sbComp(i).fire && discarded.orR) {
      discarded := discarded - 1.U
    }
    produces(i).enq.valid := io.produceReq.fire && unitMatch(i)
    produces(i).enq.bits := newProduce
    completionInputs(i).valid := io.sbComp(i).valid && produces(i).deq.valid && !discarded.orR && !io.clear
    completionInputs(i).bits := produces(i).deq.bits
    io.sbComp(i).ready := (discarded.orR || completionInputs(i).ready) && produces(i).deq.valid && !io.clear
    produces(i).deq.ready := io.sbComp(i).fire
    when(io.sbComp(i).valid) {
      assert(io.sbComp(i).bits.isResource, "Ordinary Produce was routed to Resource Scheduler")
      assert(produces(i).deq.valid, "Resource completion has no registered physical descriptor")
    }
  }
  // 暂存 CSR 只在写握手成功时修改；Wait/Produce 快照完成后清除各自的暂存字段。
  when(write) {
    switch(addr) {
      is(ResourceTcsr.context.U) { context := data(21, 0) }
      is(ResourceTcsr.waitFree.U) { waitFree := data }
      is(ResourceTcsr.waitReady.U) { waitReady := data }
      is(ResourceTcsr.waitQos.U) { waitQos := data(2, 0).asSInt }
      is(ResourceTcsr.waitPhase.U) { waitPhase := data }
      is(ResourceTcsr.consumeReady.U) { consumeReady := data }
    }
  }
  when(admitWait) {
    waitFree := 0.U
    waitReady := 0.U
    waitQos := 0.S
    waitPhase := 0.U
  }
  when(io.produceReq.fire) { consumeReady := 0.U }

  // 所有已登记 Wait 先进入 None-Scheduling Queue，登记不需要查询当前资源代次。
  nonSchedulingQueue.enq.valid := admitWait
  nonSchedulingQueue.enq.bits := newWait

  // 每槽并行预筛选的结果打拍后参与仲裁；Local 表仍负责选中操作的合法性、
  // 选举角色和原子更新。两处共用 waitStatus 语义，但不再组合级联预筛选与仲裁。
  private val localEligibleNext = Wire(Vec(issueEntries, Bool()))
  private val eligibleNext = Wire(Vec(issueEntries, Bool()))
  for (i <- 0 until issueEntries) {
    val entry = issueQueue(i)
    val (localReady, _) = ResourceTable.waitStatus(entry.ready(31, 0), entry.free(31, 0), entry.phase(31, 0), local.io.state)
    val (sharedReady, _) = ResourceTable.waitStatus(entry.ready(63, 32), entry.free(63, 32), entry.phase(63, 32), shared)
    localEligibleNext(i) := issueValid(i) && localReady
    eligibleNext(i) := localEligibleNext(i) && sharedReady
  }

  // 有符号 QoS 越大越优先；相同 QoS 保留较小下标，即登记年龄更老的项目。
  // 索引从左到右单调递增，平衡树在相等 QoS 时取左侧即保留更老的项目。
  private class Candidate extends Bundle {
    val valid = Bool()
    val index = UInt(issueIndexWidth.W)
    val qos = SInt(3.W)
  }
  private val selection = VecInit.tabulate(issueEntries) { i =>
    val candidate = Wire(new Candidate)
    candidate.valid := eligibleReg(i)
    candidate.index := i.U
    candidate.qos := issueQueue(i).qos
    candidate
  }.reduceTree { (a, b) =>
    Mux(b.valid && (!a.valid || b.qos > a.qos), b, a)
  }
  private val selectedValid = selection.valid
  private val selectedIndex = selection.index
  private val selected = if (issueEntries == 1) issueQueue(0) else issueQueue(selectedIndex)
  private val pendingWait = if (issueEntries == 1) issueQueue(0) else issueQueue(pendingIndex)
  private val canWait = selectedValid && tokens.enq.ready

  // 从命令选中到提交/失败期间暂停新事务，保证已检查的本地依赖和 token 空位不被抢占。
  private val schedule = !transactionBusy && !(write && isClear) && !recheck && !io.clear
  private val needRefresh = VecInit.tabulate(issueEntries) { i =>
    localEligibleReg(i) && !eligibleReg(i) &&
      (issueQueue(i).ready(63, 32) | issueQueue(i).free(63, 32)).orR
  }.reduceTree(_ || _)
  // 副本中的未就绪状态也可能过期，因此刷新请求与有效工作交替进行，避免双方饿死。
  private val startRefresh = schedule && needRefresh &&
    (refreshDue || !canWait && !completions.valid)
  // Wait 与 Produce 完成交替仲裁。doWait 只是选中候选，真实发射以 token 入队为准。
  private val doProduce = schedule && !startRefresh && completions.valid && (!preferWait || !canWait)
  private val doWait = schedule && !startRefresh && canWait && !doProduce

  // 同一操作拆成 Local/Shared 两个物理掩码；只有两侧均成功时才提交本地一侧。
  private def command(shared: Boolean): ResourceCommand = {
    val lo = if (shared) 32 else 0
    val hi = lo + 31
    val cmd = WireDefault(0.U.asTypeOf(new ResourceCommand))
    cmd.op := Mux(doProduce, ResourceOp.produce, ResourceOp.tryAlloc)
    cmd.ready := Mux(doProduce, completions.bits.consume(hi, lo), selected.ready(hi, lo))
    cmd.free := Mux(doProduce, 0.U, selected.free(hi, lo))
    cmd.publish := Mux(doProduce, completions.bits.publish(hi, lo), 0.U)
    cmd.consumers := Mux(cmd.publish.orR, completions.bits.consumers, 0.U)
    cmd.phase := selected.phase(hi, lo)
    cmd
  }
  private val localCommand = command(shared = false)
  private val sharedCommand = command(shared = true)
  // ResourceTable 只读取寄存的命令，切断 QoS/年龄仲裁与资源表检查之间的组合路径。
  local.io.command := pendingLocal
  private val needsShared = (pendingShared.ready | pendingShared.free | pendingShared.publish).orR

  // 选中的 Wait 从当拍起固定槽位；Produce 完成握手只转移描述符所有权，不立即改表。
  when(doProduce || doWait || startRefresh) {
    transactionState := Mux(startRefresh, sendReq, checkLocal)
    pendingShared := sharedCommand
    pendingLocal := localCommand
    pendingIndex := selectedIndex
    pendingErrorAddr := Mux(doProduce, ResourceTcsr.produce.U | completionUnit, ResourceTcsr.waitToken.U)
    when(startRefresh) {
      pendingShared := 0.U.asTypeOf(new ResourceCommand)
      pendingShared.op := ResourceOp.snapshot
    }
  }

  // 检查结果先决定下一拍进入哪个状态；本地提交不再组合依赖整表 success。
  when(localCheck) {
    pendingLocalRole := local.io.result.role
    transactionState := Mux(local.io.result.success, Mux(needsShared, sendReq, commitLocal), idle)
    when(pendingLocal.op === ResourceOp.tryAlloc) {
      assert(local.io.result.success, "Selected Wait lost its local dependencies")
    }
  }
  when(localCommit) { transactionState := idle }

  // 本地 Wait 在提交拍发射；共享 Wait 等成功响应，资源更新、token 入队和 IQ 删除同拍发生。
  completions.ready := doProduce
  private val localWait = localCommit && pendingLocal.op === ResourceOp.tryAlloc
  private val sharedWait = sharedSuccess && pendingShared.op === ResourceOp.tryAlloc
  tokens.enq.valid := localWait || sharedWait
  tokens.enq.bits.token.token := pendingWait.token
  tokens.enq.bits.token.role := Mux(sharedWait && io.shared.resp.bits.role =/= ResourceRole.normal,
    io.shared.resp.bits.role, pendingLocalRole)
  tokens.enq.bits.localMask := pendingWait.ready(31, 0) | pendingWait.free(31, 0)
  when(localWait || sharedWait) {
    assert(tokens.enq.ready, "Allocation lost its reserved token slot")
  }
  when(sharedDone && pendingShared.op === ResourceOp.snapshot) {
    assert(io.shared.resp.bits.success, "Shared snapshot must succeed")
  }
  when(sharedDone) {
    assert(!(io.shared.resp.bits.success && io.shared.resp.bits.error))
  }

  // Global 失败时 Local 不发生任何部分更新；非法 Produce 报错后结束该笔事务。
  local.io.commit := localCommit || sharedCommit
  local.io.clear := Mux(io.clear, "hffffffff".U(32.W), Mux(write && isClear, data(31, 0), 0.U(32.W)))
  // 变更当拍的检查仍看到旧状态，因此下一拍停发并重查，再下一拍使用新结果。
  // 每拍直接记录是否发生变更，不能依赖 schedule 解除，否则 recheck 会自锁。
  recheck := local.io.commit || local.io.clear.orR || sharedDone
  private val csrFault = io.instReq.fire && csrError
  private val transactionFault = localCheck && local.io.result.error || sharedDone && io.shared.resp.bits.error
  // 错误 valid 和地址同拍寄存；事务地址已在仲裁时快照，地址选择不再经过表内 error。
  io.error := RegNext(csrFault || transactionFault, false.B)
  io.errorAddr := RegEnable(Mux(csrFault, addr, pendingErrorAddr), 0.U(10.W), csrFault || transactionFault)
  io.busy := waitCount.orR || hasProduce || transactionBusy || tokens.deq.valid

  // Wait 的使用期从登记延续到软件弹出 token；Produce 延续到事务提交/失败。
  // 完成握手后描述符离开队列，由 pendingLocalMask 保留引用，直至事务结束。外部 clear
  // 不丢弃队列引用，迟到完成和保留的 Wait/token 仍须排空后才能重新初始化。
  private val acquiredLocal = Mux(admitWait, newWait.ready | newWait.free, newProduce.consume | newProduce.publish)
  for (r <- 0 until 32) {
    val acquire = (admitWait || io.produceReq.fire) && acquiredLocal(r)
    val release = PopCount(Seq(tokens.deq.fire && tokens.deq.bits.localMask(r)) ++ produces.map { q =>
      q.deq.fire && (q.deq.bits.consume(r) || q.deq.bits.publish(r))
    })
    when(acquire || release.orR) {
      assert(localUsers(r) +& acquire.asUInt >= release, "Local Resource use count underflow")
      localUsers(r) := localUsers(r) + acquire.asUInt - release
    }
  }

  // 压缩局部化：槽位 i 只在本拍寄存器中看到 i-1 为空且自己有效时前移一格，
  // 不级联前一项的下一拍状态，也不提前用“即将发射”补洞。多个互不相邻的搬移
  // 可以同拍发生；被选中进入本地/共享事务的槽位取消本拍搬移，保证 pendingIndex
  // 在事务结束前始终指向原表项。NSQ 只补物理尾槽，与搬移、发射并行不冲突。
  private val issued = tokens.enq.fire
  nonSchedulingQueue.deq.ready := !issueValid(issueEntries - 1) && !io.clear
  private val issueRemove = VecInit.tabulate(issueEntries)(i => issued && pendingIndex === i.U)
  private val move = VecInit.tabulate(issueEntries) { i =>
    if (i == 0) false.B else {
      val held = transactionBusy && pendingShared.op === ResourceOp.tryAlloc && pendingIndex === i.U ||
        doWait && selectedIndex === i.U
      issueValid(i) && !issueValid(i - 1) && !issueRemove(i) && !held
    }
  }
  for (i <- 0 until issueEntries) {
    localEligibleReg(i) := localEligibleNext(i)
    eligibleReg(i) := eligibleNext(i)
    when(move(i) || issueRemove(i)) {
      issueValid(i) := false.B
      localEligibleReg(i) := false.B
      eligibleReg(i) := false.B
    }
    // 搬移目标为空，与本槽移出/发射互斥；就绪位使用源表项本拍的检查结果。
    if (i < issueEntries - 1) {
      when(move(i + 1)) {
        issueValid(i) := true.B
        issueQueue(i) := issueQueue(i + 1)
        localEligibleReg(i) := localEligibleNext(i + 1)
        eligibleReg(i) := eligibleNext(i + 1)
      }
    }
    if (i == issueEntries - 1) {
      when(nonSchedulingQueue.deq.fire) {
        issueValid(i) := true.B
        issueQueue(i) := nonSchedulingQueue.deq.bits
        localEligibleReg(i) := false.B
        eligibleReg(i) := false.B
      }
    }
  }
  when(issued) { preferWait := false.B }
  // 每次推进有效工作后让出一次刷新机会；共享响应返回后清除刷新请求，继续有效工作。
  when(completions.fire) { preferWait := true.B }
  when(sharedDone) {
    refreshDue := false.B
  }.elsewhen(issued || completions.fire) {
    refreshDue := true.B
  }
  // 从等待队列迁入 Issue Queue 不释放登记额度；额度只由 Wait 登记和真实发射增减。
  when(admitWait =/= issued) {
    waitCount := Mux(issued, waitCount - 1.U, waitCount + 1.U)
  }
  // 外部 clear 只清资源，NSQ/IQ 中尚未发射的 Wait 仍保留登记额度。
  assert(waitCount === nonSchedulingQueue.count +& PopCount(issueValid), "Wait queues lost a registered entry")
}
