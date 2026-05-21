package vcache.repl

import chisel3._
import chisel3.util.random.LFSR

final private[vcache] class RandomState(numWays: Int) extends ReplacementPolicyState(numWays) {
  private val lfsrWidth = wayWidth.max(4)
  private val lfsr      = LFSR(lfsrWidth)

  override def getVictim(): UInt =
    if (numWays == 1) {
      zeroWay
    } else {
      val raw = lfsr(wayWidth - 1, 0)
      Mux(raw < numWays.U, raw, zeroWay)
    }

  override def update(accessedWay: UInt, isHit: Bool): Unit = {}

  override def reset(): Unit = {}
}
