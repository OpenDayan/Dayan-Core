package rvtng.flexvec

import chisel3._
import chisel3.util._

/*
* FlexVec 模块，执行向量 Fork 的单元
*
*/

class VecVForkReq(params: VecParams) extends Bundle {
    val csr = new FlexVecTCSR()
}

class VecVFork(params: VecParams) extends Module {

}

