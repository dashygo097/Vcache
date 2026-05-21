package vcache

import chisel3._
import chisel3.util.{ RRArbiter, log2Ceil, MuxLookup }

class MultiPortCacheFrontend[T <: Data](
  gen: T,
  p: CacheParams,
  numPorts: Int
) extends Module {
  require(numPorts >= 1)
  require(p.sourceWidth >= log2Ceil(numPorts).max(1))

  val upper = IO(Flipped(new CacheMultiPortIO(gen, p, numPorts)))
  val inner = IO(new CachePortIO(gen, p))

  private val arb = Module(new RRArbiter(new CacheReq(gen, p), numPorts))

  for (i <- 0 until numPorts) {
    arb.io.in(i).valid       := upper.req(i).valid
    arb.io.in(i).bits        := upper.req(i).bits
    arb.io.in(i).bits.source := i.U

    upper.req(i).ready := arb.io.in(i).ready

    upper.resp(i).valid := inner.resp.valid && inner.resp.bits.source === i.U
    upper.resp(i).bits  := inner.resp.bits
  }

  inner.req.valid  := arb.io.out.valid
  inner.req.bits   := arb.io.out.bits
  arb.io.out.ready := inner.req.ready

  inner.resp.ready := MuxLookup(inner.resp.bits.source, false.B)(
    (0 until numPorts).map(i => i.U -> upper.resp(i).ready)
  )
}
