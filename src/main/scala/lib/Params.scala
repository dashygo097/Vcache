package vcache

import vcache.repl.ReplPolicy
import chisel3.util.log2Ceil

sealed trait CacheAccess {
  def supportsWrite: Boolean
}

object CacheAccess {
  case object ReadOnly extends CacheAccess {
    override def supportsWrite: Boolean = false
  }

  case object ReadWrite extends CacheAccess {
    override def supportsWrite: Boolean = true
  }
}

sealed trait CacheMissMode

object CacheMissMode {
  case object Blocking    extends CacheMissMode
  case object NonBlocking extends CacheMissMode
}

final case class CacheParams(
  addrWidth: Int,
  dataWidth: Int,
  wordsPerLine: Int,
  numSets: Int,
  numWays: Int,
  access: CacheAccess,
  missMode: CacheMissMode,
  replPolicy: ReplPolicy,
  numReqPorts: Int = 1,
  numRespPorts: Int = 1,
  sourceWidth: Int = 1
) {
  require(addrWidth > 0)
  require(dataWidth > 0)
  require(dataWidth % 8 == 0)
  require(wordsPerLine >= 1)
  require(numSets >= 1)
  require(numWays >= 1)
  require(numReqPorts >= 1)
  require(numRespPorts >= 1)
  require(sourceWidth >= 1)

  val dataBytes: Int       = dataWidth / 8
  val lineWidth: Int       = dataWidth * wordsPerLine
  val lineBytes: Int       = dataBytes * wordsPerLine
  val byteOffsetWidth: Int = log2Ceil(dataBytes)
  val wordOffsetBits: Int  = log2Ceil(wordsPerLine)
  val setIndexBits: Int    = log2Ceil(numSets)
  val wayBits: Int         = log2Ceil(numWays).max(1)
  val tagWidth: Int        = addrWidth - setIndexBits - wordOffsetBits - byteOffsetWidth

  require(tagWidth > 0)

  def directMapped: CacheParams =
    copy(numWays = 1)

  def fullyAssociative: CacheParams =
    copy(numSets = 1)

  def readOnly: CacheParams =
    copy(access = CacheAccess.ReadOnly)

  def readWrite: CacheParams =
    copy(access = CacheAccess.ReadWrite)

  def blocking: CacheParams =
    copy(missMode = CacheMissMode.Blocking)

  def nonBlocking: CacheParams =
    copy(missMode = CacheMissMode.NonBlocking)

  def withPorts(reqPorts: Int, respPorts: Int, sourceBits: Int): CacheParams =
    copy(numReqPorts = reqPorts, numRespPorts = respPorts, sourceWidth = sourceBits)
}
