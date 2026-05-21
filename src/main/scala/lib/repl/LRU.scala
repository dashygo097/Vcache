package vcache.repl

import chisel3._
import chisel3.util.{ log2Ceil, Cat }

final private[vcache] class LRUState(numWays: Int) extends ReplacementPolicyState(numWays) {
  private val ageWidth = log2Ceil(numWays + 1).max(1)
  private val ages     = RegInit(VecInit(Seq.tabulate(numWays)(i => i.U(ageWidth.W))))

  override def getVictim(): UInt = {
    val tagged = (0 until numWays).map { i =>
      Cat(ages(i), i.U(wayWidth.W))
    }

    val maxTagged = tagged.reduce { (a, b) =>
      val aAge = a(wayWidth + ageWidth - 1, wayWidth)
      val bAge = b(wayWidth + ageWidth - 1, wayWidth)

      Mux(aAge > bAge, a, b)
    }

    maxTagged(wayWidth - 1, 0)
  }

  override def update(accessedWay: UInt, isHit: Bool): Unit = {
    val currentAge = ages(accessedWay)

    for (i <- 0 until numWays)
      when(i.U === accessedWay) {
        ages(i) := 0.U
      }.elsewhen(ages(i) < currentAge) {
        ages(i) := ages(i) + 1.U
      }
  }

  override def reset(): Unit =
    ages := VecInit(Seq.tabulate(numWays)(i => i.U(ageWidth.W)))
}
