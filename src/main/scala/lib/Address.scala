package vcache

import chisel3._
import chisel3.util.Cat

class CacheAddress(p: CacheParams) {
  def tag(addr: UInt): UInt =
    addr(p.addrWidth - 1, p.setIndexBits + p.wordOffsetBits + p.byteOffsetWidth)

  def set(addr: UInt): UInt =
    if (p.setIndexBits == 0) {
      0.U(1.W)
    } else {
      addr(p.setIndexBits + p.wordOffsetBits + p.byteOffsetWidth - 1, p.wordOffsetBits + p.byteOffsetWidth)
    }

  def word(addr: UInt): UInt =
    if (p.wordOffsetBits == 0) {
      0.U(1.W)
    } else {
      addr(p.wordOffsetBits + p.byteOffsetWidth - 1, p.byteOffsetWidth)
    }

  def lineAddr(tag: UInt, set: UInt, word: UInt): UInt = {
    val byteZero = 0.U(p.byteOffsetWidth.W)

    if (p.setIndexBits > 0 && p.wordOffsetBits > 0) {
      Cat(tag, set(p.setIndexBits - 1, 0), word(p.wordOffsetBits - 1, 0), byteZero)
    } else if (p.setIndexBits > 0) {
      Cat(tag, set(p.setIndexBits - 1, 0), byteZero)
    } else if (p.wordOffsetBits > 0) {
      Cat(tag, word(p.wordOffsetBits - 1, 0), byteZero)
    } else {
      Cat(tag, byteZero)
    }
  }

  def baseLineAddr(addr: UInt): UInt =
    lineAddr(tag(addr), set(addr), 0.U)
}
