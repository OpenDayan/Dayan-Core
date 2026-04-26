package rvtng.neomat

import chisel3._
import chisel3.util._

class MatTaskRouteState extends Module {
  val io = IO(new Bundle {
    val issueMat = Input(Bool())
    val issueConv = Input(Bool())
    val finish = Input(Bool())
    val instValid = Input(Bool())
    val instIsConv = Input(Bool())

    val exeLdAAck = Input(Bool())
    val exeLdARelease = Input(Bool())
    val exeLdBAck = Input(Bool())
    val exeLdBRelease = Input(Bool())

    val activeTaskValid = Output(Bool())
    val ownerIsConv = Output(Bool())
    val routeConv = Output(Bool())

    val matLdAAck = Output(Bool())
    val convLdAAck = Output(Bool())
    val matLdARelease = Output(Bool())
    val convLdARelease = Output(Bool())
    val matLdBAck = Output(Bool())
    val convLdBAck = Output(Bool())
    val matLdBRelease = Output(Bool())
    val convLdBRelease = Output(Bool())
  })

  val activeTaskValid = RegInit(false.B)
  val ownerIsConv = RegInit(false.B)

  when(io.issueMat) {
    activeTaskValid := true.B
    ownerIsConv := false.B
  }.elsewhen(io.issueConv) {
    activeTaskValid := true.B
    ownerIsConv := true.B
  }.elsewhen(io.finish) {
    activeTaskValid := false.B
  }

  val idleRouteConv = io.instValid && io.instIsConv
  io.activeTaskValid := activeTaskValid
  io.ownerIsConv := ownerIsConv
  io.routeConv := Mux(activeTaskValid, ownerIsConv, idleRouteConv)

  io.matLdAAck := !ownerIsConv && io.exeLdAAck
  io.convLdAAck := ownerIsConv && io.exeLdAAck
  io.matLdARelease := !ownerIsConv && io.exeLdARelease
  io.convLdARelease := ownerIsConv && io.exeLdARelease
  io.matLdBAck := !ownerIsConv && io.exeLdBAck
  io.convLdBAck := ownerIsConv && io.exeLdBAck
  io.matLdBRelease := !ownerIsConv && io.exeLdBRelease
  io.convLdBRelease := ownerIsConv && io.exeLdBRelease
}
