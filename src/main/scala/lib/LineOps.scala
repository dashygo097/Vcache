package vcache

import chisel3._
import chisel3.util.{ Cat, Fill }

final class CacheLineOps[T <: Data](gen: T, p: CacheParams) {
  def zeroWord: T =
    0.U.asTypeOf(gen)

  def zeroLine: UInt =
    0.U(p.lineWidth.W)

  def fullStrb: UInt =
    Fill(p.dataBytes, 1.U(1.W))

  def lastWord: UInt =
    (p.wordsPerLine - 1).U(p.wordWidth.W)

  def wrapWord(value: UInt): UInt =
    Mux(value === lastWord, 0.U(p.wordWidth.W), value + 1.U)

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
