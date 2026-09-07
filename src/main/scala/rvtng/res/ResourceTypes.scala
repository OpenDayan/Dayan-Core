package rvtng.res

import chisel3._
import chisel3.util._

/** 本地与全局资源表共用的操作编码：尝试分配、完成生产/消费、读取状态快照。 */
object ResourceOp extends ChiselEnum {
  val tryAlloc, produce, snapshot = Value
}

/** Wait 发射角色；软件弹出对应 token 时将其记录到 TOKEN_EXT。 */
object ResourceRole {
  def normal: UInt = 0.U(2.W)
  def producer: UInt = 1.U(2.W)
  def consumer: UInt = 2.U(2.W)
}

/** 权威资源表的一项；valid 表示 READY，busy 表示 BUSY，两者均为零表示 FREE。
  * phase 是生命周期代号，仅在最后一次消费使 READY 返回 FREE 时翻转。
  */
class ResourceEntry extends Bundle {
  val valid = Bool()
  val busy = Bool()
  val phase = Bool()
  val consumers = UInt(8.W)
}

/** 32 项物理资源的状态快照；每个掩码的 bit r 对应物理资源 r，不携带消费者计数。 */
class ResourceSnapshot extends Bundle {
  val valid = UInt(32.W)
  val busy = UInt(32.W)
  val phase = UInt(32.W)
}

/** 对一张 32 项物理资源表的原子请求。
  * Try-Alloc 使用 ready/free 和逐资源期望 phase；Produce 的 ready 是消费集合，publish 至多一位。
  * Local/Shared 拆分后，Produce 在其中一张表上可以没有任何操作。
  */
class ResourceCommand extends Bundle {
  val op = ResourceOp()
  val ready = UInt(32.W)
  val free = UInt(32.W)
  val publish = UInt(32.W)
  val consumers = UInt(8.W)
  val phase = UInt(32.W)
}

/** success 表示整组操作成功；error 区分非法操作与正常竞争失败，state 为操作后的快照。 */
class ResourceResult extends Bundle {
  val success = Bool()
  val error = Bool()
  val role = UInt(2.W)
  val state = new ResourceSnapshot
}

/** 从 LocalScheduler 看向 GlobalMgr 的 req/resp 流式接口。
  * 每核最多一笔未完成请求，响应有序返回，无需事务编号；两端都必须遵守握手背压。
  */
class ShareResourcePort extends Bundle {
  val req = Decoupled(new ResourceCommand)
  val resp = Flipped(Decoupled(new ResourceResult))
}

/** 成功发射的 Wait 及其选举角色，进入全局 Produce/Bar[0] token 队列。 */
class ResourceToken extends Bundle {
  val token = UInt(64.W)
  val role = UInt(2.W)
}

/** 已登记的 Wait 快照；掩码低 32 位为 Local、高 32 位为 Shared，均已完成物理地址映射。 */
class ResourceWait extends Bundle {
  val ready = UInt(64.W)
  val free = UInt(64.W)
  val qos = SInt(3.W)
  val token = UInt(64.W)
  val phase = UInt(64.W)
}

/** 单元尚未完成的 Produce 描述符，保存指令接受时的物理掩码，避免 Context2 切换影响。 */
class ResourceProduce extends Bundle {
  val consume = UInt(64.W)
  val publish = UInt(64.W)
  val consumers = UInt(8.W)
}
