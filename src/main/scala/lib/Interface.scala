package vcache

import chisel3._
import chisel3.util.Decoupled

class CacheReq[T <: Data](gen: T, p: CacheParams) extends Bundle {
  val cmd    = CacheCommand()
  val addr   = UInt(p.addrWidth.W)
  val data   = gen
  val strb   = UInt(p.dataBytes.W)
  val source = UInt(p.sourceWidth.W)
}

class CacheReadReq(p: CacheParams) extends Bundle {
  val addr   = UInt(p.addrWidth.W)
  val source = UInt(p.sourceWidth.W)
}

class CacheResp[T <: Data](gen: T, p: CacheParams) extends Bundle {
  val data   = gen
  val source = UInt(p.sourceWidth.W)
  val hit    = Bool()
  val last   = Bool()
}

class CacheIO[T <: Data](gen: T, p: CacheParams) extends Bundle {
  val req  = Flipped(Vec(p.numReqPorts, Decoupled(new CacheReq(gen, p))))
  val resp = Vec(p.numRespPorts, Decoupled(new CacheResp(gen, p)))
}

class SinglePortCacheIO[T <: Data](gen: T, p: CacheParams) extends Bundle {
  val req  = Flipped(Decoupled(new CacheReq(gen, p)))
  val resp = Decoupled(new CacheResp(gen, p))
}
