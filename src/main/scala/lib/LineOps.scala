package vcache

import chisel3._
import chisel3.util.Cat

final class CacheLineOps[T <: Data](gen: T, p: CacheParams) {
  def zeroWord: T =
    0.U.asTypeOf(gen)

  def zeroLine: UInt =
    0.U(p.lineWidth.W)

  def extractWord(line: UInt, wordOffset: UInt): T = {
    val words = VecInit((0 until p.wordsPerLine).map { i =>
      line((i + 1) * p.dataWidth - 1, i * p.dataWidth).asTypeOf(gen)
    })

    words(wordOffset)
  }

  def lineToVec(line: UInt): Vec[T] =
    VecInit((0 until p.wordsPerLine).map { i =>
      line((i + 1) * p.dataWidth - 1, i * p.dataWidth).asTypeOf(gen)
    })

  def vecToLine(vec: Vec[T]): UInt =
    vec.asUInt

  def applyStrb(oldWord: UInt, newWord: UInt, strb: UInt): UInt = {
    val bytes = (0 until p.dataBytes).map { i =>
      val oldByte = oldWord(8 * i + 7, 8 * i)
      val newByte = newWord(8 * i + 7, 8 * i)

      Mux(strb(i), newByte, oldByte)
    }

    Cat(bytes.reverse)
  }

  def updateWord(line: UInt, wordOffset: UInt, data: T, strb: UInt): UInt = {
    val words = VecInit((0 until p.wordsPerLine).map { i =>
      val oldWord = line((i + 1) * p.dataWidth - 1, i * p.dataWidth)
      val newWord = applyStrb(oldWord, data.asUInt, strb)

      Mux(wordOffset === i.U, newWord, oldWord)
    })

    words.asUInt
  }
}
