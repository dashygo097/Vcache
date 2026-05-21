package vcache.repl

import chisel3._
import chisel3.util.{ PriorityEncoder, log2Ceil }

sealed trait ReplacementPolicy {
  def desiredName: String
  def aliases: Seq[String] = Seq(desiredName)

  private[vcache] def makeState(numWays: Int): ReplacementPolicyState

  final def build(numWays: Int): ReplacementPolicyState = {
    require(numWays >= 1, s"$desiredName replacement policy requires numWays >= 1")
    makeState(numWays)
  }
}

object ReplacementPolicy {
  case object Random extends ReplacementPolicy {
    override def desiredName: String  = "random"
    override def aliases: Seq[String] = Seq("random", "rand")

    override private[vcache] def makeState(numWays: Int): ReplacementPolicyState =
      new RandomState(numWays)
  }

  case object FIFO extends ReplacementPolicy {
    override def desiredName: String = "fifo"

    override private[vcache] def makeState(numWays: Int): ReplacementPolicyState =
      new FIFOState(numWays)
  }

  case object LFU extends ReplacementPolicy {
    override def desiredName: String = "lfu"

    override private[vcache] def makeState(numWays: Int): ReplacementPolicyState =
      new LFUState(numWays)
  }

  case object LRU extends ReplacementPolicy {
    override def desiredName: String = "lru"

    override private[vcache] def makeState(numWays: Int): ReplacementPolicyState =
      new LRUState(numWays)
  }

  case object PseudoLRU extends ReplacementPolicy {
    override def desiredName: String  = "plru"
    override def aliases: Seq[String] = Seq("plru", "pseudo_lru", "pseudolru")

    override private[vcache] def makeState(numWays: Int): ReplacementPolicyState =
      new PseudoLRUState(numWays)
  }

  def available: Seq[ReplacementPolicy] =
    Seq(Random, FIFO, LFU, LRU, PseudoLRU)

  def fromString(name: String): Option[ReplacementPolicy] = {
    val key = name.trim.toLowerCase
    available.find(_.aliases.exists(_ == key))
  }

  def availableNames: Seq[String] =
    available.map(_.desiredName)
}

abstract class ReplacementPolicyState(val numWays: Int) {
  final protected val wayWidth: Int = log2Ceil(numWays).max(1)

  def getVictim(): UInt
  def update(accessedWay: UInt, isHit: Bool): Unit
  def reset(): Unit

  final protected def zeroWay: UInt =
    0.U(wayWidth.W)

  final protected def lastWay: UInt =
    (numWays - 1).U(wayWidth.W)

  final protected def wrapInc(value: UInt): UInt =
    Mux(value === lastWay, zeroWay, value + 1.U)

  final protected def priorityWay(bits: Seq[Bool]): UInt = {
    require(bits.length == numWays)

    if (numWays == 1) {
      zeroWay
    } else {
      PriorityEncoder(VecInit(bits)).pad(wayWidth)
    }
  }
}
