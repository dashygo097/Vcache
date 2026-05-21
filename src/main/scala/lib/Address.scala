package vcache

import chisel3._
import chisel3.util.Cat

final class CacheAddress(p: CacheParams) {
  private def catParts(parts: Seq[UInt]): UInt =
    parts.reduceLeft((a, b) => Cat(a, b))

  def tag(addr: UInt): UInt =
    addr(p.addrWidth - 1, p.setIndexWidth + p.wordOffsetWidth + p.byteOffsetWidth)

  def set(addr: UInt): UInt =
    if (p.setIndexWidth == 0) {
      0.U(p.setWidth.W)
    } else {
      addr(
        p.setIndexWidth + p.wordOffsetWidth + p.byteOffsetWidth - 1,
        p.wordOffsetWidth + p.byteOffsetWidth
      )
    }

  def word(addr: UInt): UInt =
    if (p.wordOffsetWidth == 0) {
      0.U(p.wordWidth.W)
    } else {
      addr(p.wordOffsetWidth + p.byteOffsetWidth - 1, p.byteOffsetWidth)
    }

  def lineAddr(tag: UInt, set: UInt, word: UInt): UInt = {
    val setPart =
      if (p.setIndexWidth > 0) Seq(set(p.setIndexWidth - 1, 0)) else Seq.empty

    val wordPart =
      if (p.wordOffsetWidth > 0) Seq(word(p.wordOffsetWidth - 1, 0)) else Seq.empty

    val bytePart =
      if (p.byteOffsetWidth > 0) Seq(0.U(p.byteOffsetWidth.W)) else Seq.empty

    catParts(Seq(tag) ++ setPart ++ wordPart ++ bytePart)
  }

  def baseLineAddr(addr: UInt): UInt =
    lineAddr(tag(addr), set(addr), 0.U(p.wordWidth.W))
}
