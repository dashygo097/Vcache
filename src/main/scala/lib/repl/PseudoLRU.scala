package vcache.repl

import chisel3._
import chisel3.util.UIntToOH

final private[vcache] class PseudoLRUState(numWays: Int) extends ReplacementPolicyState(numWays) {
  private val used = RegInit(VecInit(Seq.fill(numWays)(false.B)))

  override def getVictim(): UInt =
    priorityWay(used.map(!_))

  override def update(accessedWay: UInt, isHit: Bool): Unit = {
    val accessMask    = UIntToOH(accessedWay, numWays)
    val usedAfterThis = used.asUInt | accessMask
    val allUsed       = usedAfterThis.andR

    when(allUsed) {
      for (i <- 0 until numWays)
        used(i) := i.U === accessedWay
    }.otherwise {
      used(accessedWay) := true.B
    }
  }

  override def reset(): Unit =
    used := VecInit(Seq.fill(numWays)(false.B))
}
