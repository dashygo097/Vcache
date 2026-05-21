package vcache.repl

import chisel3._

final private[vcache] class FIFOState(numWays: Int) extends ReplacementPolicyState(numWays) {
  private val pointer = RegInit(zeroWay)

  override def getVictim(): UInt =
    pointer

  override def update(accessedWay: UInt, isHit: Bool): Unit =
    when(!isHit) {
      pointer := wrapInc(pointer)
    }

  override def reset(): Unit =
    pointer := zeroWay
}
