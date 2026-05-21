package vcache.repl

import chisel3._

final private[vcache] class LFUState(numWays: Int) extends ReplacementPolicyState(numWays) {
  private val countWidth = 8
  private val maxCount   = ((BigInt(1) << countWidth) - 1).U(countWidth.W)
  private val counts     = RegInit(VecInit(Seq.fill(numWays)(0.U(countWidth.W))))

  private def minCount(): UInt =
    counts.reduce((a, b) => Mux(a < b, a, b))

  override def getVictim(): UInt =
    priorityWay(counts.map(_ === minCount()))

  override def update(accessedWay: UInt, isHit: Bool): Unit =
    when(isHit) {
      when(counts(accessedWay) =/= maxCount) {
        counts(accessedWay) := counts(accessedWay) + 1.U
      }
    }.otherwise {
      counts(accessedWay) := 1.U
    }

  override def reset(): Unit =
    counts := VecInit(Seq.fill(numWays)(0.U(countWidth.W)))
}
