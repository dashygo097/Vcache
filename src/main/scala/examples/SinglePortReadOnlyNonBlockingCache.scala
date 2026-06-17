package examples

import vcache._
import vcache.nonblocking._
import vcache.repl._
import vutils._
import chisel3._

object SinglePortReadOnlyNonBlockingCacheExample extends App {
  val p = CacheParams(
    addrWidth = 32,
    dataWidth = 32,
    wordsPerLine = 4,
    numSets = 64,
    numWays = 1,
    access = CacheAccess.ReadOnly,
    missMode = CacheMissMode.NonBlocking,
    replPolicy = ReplPolicy.FIFO
  )

  DesignEmitter.emit(
    gen = new ReadOnlyNonBlockingCache(UInt(32.W), p),
    filename = "single_port_read_only_nonblocking_cache",
    target = SystemVerilog,
    info = true,
    lowering = true,
  )
}
