package vcache.blocking

import vcache._
import chisel3._

class MultiPortBlockingCache[T <: Data](
  gen: T,
  p: CacheParams,
  numPorts: Int
) extends Module {
  override def desiredName: String =
    s"multi_port_blocking_cache_${p.addrWidth}x${p.dataWidth}x${p.wordsPerLine}x${p.numSets}x${p.numWays}"

  private val cacheParams =
    p.blocking.withSourceWidth(chisel3.util.log2Ceil(numPorts).max(1))

  val upper = IO(Flipped(new CacheMultiPortIO(gen, cacheParams, numPorts)))
  val lower = IO(new CachePortIO(gen, cacheParams))

  private val frontend = Module(new MultiPortCacheFrontend(gen, cacheParams, numPorts))
  private val core     = Module(new BlockingCache(gen, cacheParams))

  for (i <- 0 until numPorts) {
    frontend.upper.req(i).valid := upper.req(i).valid
    frontend.upper.req(i).bits  := upper.req(i).bits
    upper.req(i).ready          := frontend.upper.req(i).ready

    upper.resp(i).valid          := frontend.upper.resp(i).valid
    upper.resp(i).bits           := frontend.upper.resp(i).bits
    frontend.upper.resp(i).ready := upper.resp(i).ready
  }

  core.upper.req.valid     := frontend.inner.req.valid
  core.upper.req.bits      := frontend.inner.req.bits
  frontend.inner.req.ready := core.upper.req.ready

  frontend.inner.resp.valid := core.upper.resp.valid
  frontend.inner.resp.bits  := core.upper.resp.bits
  core.upper.resp.ready     := frontend.inner.resp.ready

  lower.req.valid      := core.lower.req.valid
  lower.req.bits       := core.lower.req.bits
  core.lower.req.ready := lower.req.ready

  core.lower.resp.valid := lower.resp.valid
  core.lower.resp.bits  := lower.resp.bits
  lower.resp.ready      := core.lower.resp.ready
}
