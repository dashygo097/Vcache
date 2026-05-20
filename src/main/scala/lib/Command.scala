package vcache

import chisel3._

object CacheCommand extends ChiselEnum {
  val Read, Write = Value
}
