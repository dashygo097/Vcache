package vcache.blocking

import vcache._
import chisel3._
import chisel3.util.{ PriorityEncoder, is, switch }

object BlockingReadOnlyCacheState extends ChiselEnum {
  val Idle, Lookup, Refill, Respond = Value
}

class BlockingReadOnlyCache[T <: Data](gen: T, p: CacheParams) extends Module {
  require(p.missMode == CacheMissMode.Blocking)
  require(p.access == CacheAccess.ReadOnly)
  require(gen.getWidth == p.dataWidth)

  override def desiredName: String =
    s"blocking_read_only_cache_${p.addrWidth}x${p.dataWidth}x${p.wordsPerLine}x${p.numSets}x${p.numWays}"

  val upper = IO(Flipped(new CacheReadOnlyPortIO(gen, p)))
  val lower = IO(new CacheReadOnlyPortIO(gen, p))

  private val addr  = new CacheAddress(p)
  private val line  = new CacheLineOps(gen, p)
  private val store = Module(new CacheStore(gen, p))

  private val state = RegInit(BlockingReadOnlyCacheState.Idle)

  private val reqAddr = RegInit(0.U(p.addrWidth.W))
  private val reqTag  = RegInit(0.U(p.tagWidth.W))
  private val reqSet  = RegInit(0.U(p.setWidth.W))
  private val reqWord = RegInit(0.U(p.wordWidth.W))

  private val selectedWay  = RegInit(0.U(p.wayWidth.W))
  private val selectedData = RegInit(0.U(p.lineWidth.W))
  private val selectedMeta = RegInit(0.U.asTypeOf(new CacheMeta(p)))

  private val refillReqSent = RegInit(false.B)
  private val fillOffset    = RegInit(0.U(p.wordWidth.W))
  private val fillValid     = RegInit(VecInit(Seq.fill(p.wordsPerLine)(false.B)))
  private val fillData      = RegInit(VecInit(Seq.fill(p.wordsPerLine)(0.U.asTypeOf(gen))))

  private val respData = RegInit(0.U.asTypeOf(gen))
  private val respHit  = RegInit(false.B)

  private def priorityWay(bits: Seq[Bool]): UInt = {
    require(bits.length == p.numWays)

    if (p.numWays == 1) {
      0.U(p.wayWidth.W)
    } else {
      PriorityEncoder(VecInit(bits)).pad(p.wayWidth)
    }
  }

  private def makeMeta(tag: UInt, valid: Bool): CacheMeta = {
    val meta = Wire(new CacheMeta(p))

    meta.tag   := tag
    meta.valid := valid
    meta.dirty := false.B

    meta
  }

  private val incomingTag  = addr.tag(upper.req.bits.addr)
  private val incomingSet  = addr.set(upper.req.bits.addr)
  private val incomingWord = addr.word(upper.req.bits.addr)

  private val storeReadSet = WireDefault(reqSet)

  when(state === BlockingReadOnlyCacheState.Idle) {
    storeReadSet := incomingSet
  }

  private val storeWriteValid = WireDefault(false.B)
  private val storeWriteSet   = WireDefault(reqSet)
  private val storeWriteWay   = WireDefault(selectedWay)
  private val storeWriteData  = WireDefault(0.U(p.lineWidth.W))
  private val storeWriteMeta  = WireDefault(0.U.asTypeOf(new CacheMeta(p)))

  private val replUpdateValid = WireDefault(false.B)
  private val replUpdateSet   = WireDefault(reqSet)
  private val replUpdateWay   = WireDefault(selectedWay)
  private val replUpdateHit   = WireDefault(false.B)

  store.io.readSet := storeReadSet

  store.io.writeValid := storeWriteValid
  store.io.writeSet   := storeWriteSet
  store.io.writeWay   := storeWriteWay
  store.io.writeData  := storeWriteData
  store.io.writeMeta  := storeWriteMeta

  store.io.victimSet := storeReadSet

  store.io.replUpdateValid := replUpdateValid
  store.io.replUpdateSet   := replUpdateSet
  store.io.replUpdateWay   := replUpdateWay
  store.io.replUpdateHit   := replUpdateHit

  upper.req.ready      := false.B
  upper.resp.valid     := false.B
  upper.resp.bits.data := 0.U.asTypeOf(gen)
  upper.resp.bits.hit  := false.B
  upper.resp.bits.last := true.B

  lower.req.valid     := false.B
  lower.req.bits.addr := 0.U
  lower.resp.ready    := false.B

  private val lookupHit = selectedMeta.valid && selectedMeta.tag === reqTag

  private val fillLineNext = Wire(Vec(p.wordsPerLine, gen.cloneType))

  for (i <- 0 until p.wordsPerLine) {
    fillLineNext(i) := Mux(
      lower.resp.fire && fillOffset === i.U,
      lower.resp.bits.data,
      fillData(i)
    )
  }

  private val filledLine = line.vecToLine(fillLineNext)

  switch(state) {
    is(BlockingReadOnlyCacheState.Idle) {
      upper.req.ready := true.B

      val hitBits = (0 until p.numWays).map { way =>
        store.io.wayMeta(way).valid && store.io.wayMeta(way).tag === incomingTag
      }

      val hasHit = hitBits.reduce(_ || _)
      val hitWay = priorityWay(hitBits)

      val invalidBits = (0 until p.numWays).map { way =>
        !store.io.wayMeta(way).valid
      }

      val hasInvalid = invalidBits.reduce(_ || _)
      val invalidWay = priorityWay(invalidBits)
      val victimWay  = Mux(hasInvalid, invalidWay, store.io.victimWay)
      val chosenWay  = Mux(hasHit, hitWay, victimWay)

      when(upper.req.fire) {
        reqAddr := upper.req.bits.addr
        reqTag  := incomingTag
        reqSet  := incomingSet
        reqWord := incomingWord

        selectedWay  := chosenWay
        selectedData := store.io.wayData(chosenWay)
        selectedMeta := store.io.wayMeta(chosenWay)

        state := BlockingReadOnlyCacheState.Lookup
      }
    }

    is(BlockingReadOnlyCacheState.Lookup) {
      when(lookupHit) {
        upper.resp.valid     := true.B
        upper.resp.bits.data := line.extractWord(selectedData, reqWord)
        upper.resp.bits.hit  := true.B
        upper.resp.bits.last := true.B

        when(upper.resp.fire) {
          replUpdateValid := true.B
          replUpdateSet   := reqSet
          replUpdateWay   := selectedWay
          replUpdateHit   := true.B

          state := BlockingReadOnlyCacheState.Idle
        }
      }.otherwise {
        replUpdateValid := true.B
        replUpdateSet   := reqSet
        replUpdateWay   := selectedWay
        replUpdateHit   := false.B

        refillReqSent := false.B
        fillOffset    := reqWord
        fillValid     := VecInit(Seq.fill(p.wordsPerLine)(false.B))

        state := BlockingReadOnlyCacheState.Refill
      }
    }

    is(BlockingReadOnlyCacheState.Refill) {
      lower.req.valid     := !refillReqSent
      lower.req.bits.addr := addr.lineAddr(reqTag, reqSet, reqWord)

      lower.resp.ready := true.B

      when(lower.req.fire) {
        refillReqSent := true.B
      }

      when(lower.resp.fire) {
        fillData(fillOffset)  := lower.resp.bits.data
        fillValid(fillOffset) := true.B
        fillOffset            := line.wrapWord(fillOffset)

        when(lower.resp.bits.last) {
          storeWriteValid := true.B
          storeWriteSet   := reqSet
          storeWriteWay   := selectedWay
          storeWriteData  := filledLine
          storeWriteMeta  := makeMeta(reqTag, true.B)

          respData := line.extractWord(filledLine, reqWord)
          respHit  := false.B

          state := BlockingReadOnlyCacheState.Respond
        }
      }
    }

    is(BlockingReadOnlyCacheState.Respond) {
      upper.resp.valid     := true.B
      upper.resp.bits.data := respData
      upper.resp.bits.hit  := respHit
      upper.resp.bits.last := true.B

      when(upper.resp.fire) {
        state := BlockingReadOnlyCacheState.Idle
      }
    }
  }
}
