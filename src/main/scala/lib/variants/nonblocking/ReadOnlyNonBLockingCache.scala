package vcache.nonblocking

import vcache._
import chisel3._

class ReadOnlyNonBlockingCache[T <: Data](gen: T, p: CacheParams) extends Module {
  override def desiredName: String =
    s"read_only_nonblocking_cache_${p.addrWidth}x${p.dataWidth}x${p.wordsPerLine}x${p.numSets}x${p.numWays}"

  private val cacheParams = p.readOnly.nonBlocking

  val upper = IO(Flipped(new CacheReadOnlyPortIO(gen, cacheParams)))
  val lower = IO(new CachePortIO(gen, cacheParams))

  private val core = Module(new NonBlockingCache(gen, cacheParams))

  core.upper.req.valid       := upper.req.valid
  core.upper.req.bits.cmd    := CacheCommand.Read
  core.upper.req.bits.addr   := upper.req.bits.addr
  core.upper.req.bits.data   := 0.U.asTypeOf(gen)
  core.upper.req.bits.strb   := 0.U
  core.upper.req.bits.source := upper.req.bits.source
  upper.req.ready            := core.upper.req.ready

  upper.resp.valid      := core.upper.resp.valid
  upper.resp.bits       := core.upper.resp.bits
  core.upper.resp.ready := upper.resp.ready

  lower.req.valid      := core.lower.req.valid
  lower.req.bits       := core.lower.req.bits
  core.lower.req.ready := lower.req.ready

  core.lower.resp.valid := lower.resp.valid
  core.lower.resp.bits  := lower.resp.bits
  lower.resp.ready      := core.lower.resp.ready
}
