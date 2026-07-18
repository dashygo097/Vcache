package vcache

import vcache.repl.ReplPolicy
import vutils.buf.BufStorageBackend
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
  lineDataBackend: BufStorageBackend = BufStorageBackend.Mem,
  metaBackend: BufStorageBackend = BufStorageBackend.Reg,
  readOnlyWordDataBackend: BufStorageBackend = BufStorageBackend.SyncMem,
) {
  require(addrWidth > 0)
  require(dataWidth > 0)
  require(dataWidth % 8 == 0)
  require(wordsPerLine >= 1)
  require(numSets >= 1)
  require(numWays >= 1)

  def dataBytes: Int       = dataWidth / 8
  def lineWidth: Int       = dataWidth * wordsPerLine
  def lineBytes: Int       = dataBytes * wordsPerLine
  def byteOffsetWidth: Int = log2Ceil(dataBytes)
  def wordOffsetWidth: Int = log2Ceil(wordsPerLine)
  def setIndexWidth: Int   = log2Ceil(numSets)
  def wayWidth: Int        = log2Ceil(numWays).max(1)
  def wordWidth: Int       = wordOffsetWidth.max(1)
  def setWidth: Int        = setIndexWidth.max(1)
  def tagWidth: Int        =
    addrWidth - setIndexWidth - wordOffsetWidth - byteOffsetWidth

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
}
