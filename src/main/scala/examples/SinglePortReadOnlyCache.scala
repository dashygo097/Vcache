package examples

import vcache._
import vcache.blocking._
import vcache.repl._
import vutils._
import chisel3._

object SinglePortReadOnlyCacheExample extends App {
  val p = CacheParams(
    addrWidth = 32,
    dataWidth = 32,
    wordsPerLine = 4,
    numSets = 64,
    numWays = 1,
    access = CacheAccess.ReadOnly,
    missMode = CacheMissMode.Blocking,
    replPolicy = ReplPolicy.FIFO
  )

  DesignEmitter.emit(
    gen = new ReadOnlyBlockingCache(UInt(32.W), p),
    filename = "single_port_read_only_cache",
    target = SystemVerilog,
    info = true,
    lowering = true,
  )
}
