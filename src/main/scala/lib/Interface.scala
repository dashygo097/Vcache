package vcache

import chisel3._
import chisel3.util.Decoupled

class CacheReq[T <: Data](gen: T, p: CacheParams) extends Bundle {
  val cmd  = CacheCommand()
  val addr = UInt(p.addrWidth.W)
  val data = gen.cloneType
  val strb = UInt(p.dataBytes.W)
}

class CacheReadReq(p: CacheParams) extends Bundle {
  val addr = UInt(p.addrWidth.W)
}

class CacheResp[T <: Data](gen: T, p: CacheParams) extends Bundle {
  val data = gen.cloneType
  val hit  = Bool()
  val last = Bool()
}

class CachePortIO[T <: Data](gen: T, p: CacheParams) extends Bundle {
  val req  = Decoupled(new CacheReq(gen, p))
  val resp = Flipped(Decoupled(new CacheResp(gen, p)))
}

class CacheReadOnlyPortIO[T <: Data](gen: T, p: CacheParams) extends Bundle {
  val req  = Decoupled(new CacheReadReq(p))
  val resp = Flipped(Decoupled(new CacheResp(gen, p)))
}
