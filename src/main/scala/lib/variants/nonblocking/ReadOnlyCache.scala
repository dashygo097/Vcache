package vcache.nonblocking

import vcache._
import chisel3._
import chisel3.util.{ PriorityEncoder, Queue, is, switch }

object NonBlockingReadOnlyMshrState extends ChiselEnum {
  val Idle, Fill = Value
}

class NonBlockingReadOnlyCache[T <: Data](gen: T, p: CacheParams) extends Module {
  require(p.missMode == CacheMissMode.NonBlocking)
  require(p.access == CacheAccess.ReadOnly)
  require(gen.getWidth == p.dataWidth)

  override def desiredName: String =
    s"nonblocking_read_only_cache_${p.addrWidth}x${p.dataWidth}x${p.wordsPerLine}x${p.numSets}x${p.numWays}"

  val upper = IO(Flipped(new CacheReadOnlyPortIO(gen, p)))
  val lower = IO(new CacheReadOnlyPortIO(gen, p))

  private val addr  = new CacheAddress(p)
  private val line  = new CacheLineOps(gen, p)
  private val store = Module(new BramReadOnlyCacheStore(gen, p))

  private def makeMeta(tag: UInt, valid: Bool): CacheMeta = {
    val meta = Wire(new CacheMeta(p))
    meta.tag   := tag
    meta.valid := valid
    meta.dirty := false.B
    meta
  }

  private def priorityWay(bits: Seq[Bool]): UInt = {
    require(bits.length == p.numWays)

    if (p.numWays == 1) {
      0.U(p.wayWidth.W)
    } else {
      PriorityEncoder(VecInit(bits)).pad(p.wayWidth)
    }
  }

  private val reqPipe = Module(new Queue(new CacheReadReq(p), 4, pipe = true, flow = true))

  reqPipe.io.enq.valid := upper.req.valid
  reqPipe.io.enq.bits  := upper.req.bits
  upper.req.ready      := reqPipe.io.enq.ready

  reqPipe.io.deq.ready := false.B

  private val replayValid = RegInit(false.B)
  private val replayReq   = RegInit(0.U.asTypeOf(new CacheReadReq(p)))

  private val s1Valid     = RegInit(false.B)
  private val s1Req       = RegInit(0.U.asTypeOf(new CacheReadReq(p)))
  private val s1Tag       = RegInit(0.U(p.tagWidth.W))
  private val s1Set       = RegInit(0.U(p.setWidth.W))
  private val s1Word      = RegInit(0.U(p.wordWidth.W))
  private val s1VictimWay = RegInit(0.U(p.wayWidth.W))
  private val s1WayData   = Wire(Vec(p.numWays, UInt(p.dataWidth.W)))
  private val s1WayMeta   = Reg(Vec(p.numWays, new CacheMeta(p)))

  private val waitValid = RegInit(false.B)
  private val waitReq   = RegInit(0.U.asTypeOf(new CacheReadReq(p)))
  private val waitSet   = RegInit(0.U(p.setWidth.W))
  private val waitWord  = RegInit(0.U(p.wordWidth.W))
  private val waitHit   = RegInit(false.B)

  private val mshrState   = RegInit(NonBlockingReadOnlyMshrState.Idle)
  private val mshrReqSent = RegInit(false.B)
  private val mshrTag     = RegInit(0.U(p.tagWidth.W))
  private val mshrSet     = RegInit(0.U(p.setWidth.W))
  private val mshrWay     = RegInit(0.U(p.wayWidth.W))
  private val mshrCw      = RegInit(0.U(p.wordWidth.W))

  private val reqOffset = RegInit(0.U(p.wordWidth.W))
  private val fillValid = RegInit(VecInit(Seq.fill(p.wordsPerLine)(false.B)))
  private val fillData  = RegInit(VecInit(Seq.fill(p.wordsPerLine)(0.U.asTypeOf(gen))))

  private val storeDataWriteValid = WireDefault(false.B)
  private val storeDataWriteSet   = WireDefault(0.U(p.setWidth.W))
  private val storeDataWriteWord  = WireDefault(0.U(p.wordWidth.W))
  private val storeDataWriteWay   = WireDefault(0.U(p.wayWidth.W))
  private val storeDataWriteData  = WireDefault(0.U(p.dataWidth.W))

  private val storeMetaWriteValid = WireDefault(false.B)
  private val storeMetaWriteSet   = WireDefault(0.U(p.setWidth.W))
  private val storeMetaWriteWay   = WireDefault(0.U(p.wayWidth.W))
  private val storeMetaWriteMeta  = WireDefault(0.U.asTypeOf(new CacheMeta(p)))

  private val replUpdateValid = WireDefault(false.B)
  private val replUpdateSet   = WireDefault(0.U(p.setWidth.W))
  private val replUpdateWay   = WireDefault(0.U(p.wayWidth.W))
  private val replUpdateHit   = WireDefault(false.B)

  private val lowerRespReady = mshrState === NonBlockingReadOnlyMshrState.Fill

  private val mshrFillArriving =
    mshrState === NonBlockingReadOnlyMshrState.Fill && lower.resp.valid && lowerRespReady

  private val mshrFillCommitFire =
    mshrFillArriving && lower.resp.bits.last

  private val currentRespWord = reqOffset

  private def wordReady(word: UInt): Bool = {
    val arriving = mshrFillArriving && currentRespWord === word
    fillValid(word) || arriving
  }

  private def readMshrWord(word: UInt): T = {
    val arriving = mshrFillArriving && currentRespWord === word
    Mux(arriving, lower.resp.bits.data, fillData(word))
  }

  private val launchReq = Wire(new CacheReadReq(p))

  launchReq := Mux(replayValid, replayReq, reqPipe.io.deq.bits)

  private val launchTag  = addr.tag(launchReq.addr)
  private val launchSet  = addr.set(launchReq.addr)
  private val launchWord = addr.word(launchReq.addr)

  store.io.dataWriteValid := storeDataWriteValid
  store.io.dataWriteSet   := storeDataWriteSet
  store.io.dataWriteWord  := storeDataWriteWord
  store.io.dataWriteWay   := storeDataWriteWay
  store.io.dataWriteData  := storeDataWriteData

  store.io.metaWriteValid := storeMetaWriteValid
  store.io.metaWriteSet   := storeMetaWriteSet
  store.io.metaWriteWay   := storeMetaWriteWay
  store.io.metaWriteMeta  := storeMetaWriteMeta

  store.io.victimSet := launchSet

  store.io.replUpdateValid := replUpdateValid
  store.io.replUpdateSet   := replUpdateSet
  store.io.replUpdateWay   := replUpdateWay
  store.io.replUpdateHit   := replUpdateHit

  private val s0WayMeta = Wire(Vec(p.numWays, new CacheMeta(p)))

  for (way <- 0 until p.numWays) {
    val currentWriteForward =
      storeMetaWriteValid && storeMetaWriteSet === launchSet && storeMetaWriteWay === way.U

    s1WayData(way) := store.io.wayData(way)
    s0WayMeta(way) := Mux(currentWriteForward, storeMetaWriteMeta, store.io.wayMeta(way))
  }

  private val s0InvalidBits = (0 until p.numWays).map { way =>
    !s0WayMeta(way).valid
  }

  private val s0HasInvalid = s0InvalidBits.reduce(_ || _)
  private val s0InvalidWay = priorityWay(s0InvalidBits)
  private val s0VictimWay  = Mux(s0HasInvalid, s0InvalidWay, store.io.victimWay)

  private val s1HitBits = (0 until p.numWays).map { way =>
    s1WayMeta(way).valid && s1WayMeta(way).tag === s1Tag
  }

  private val s1CacheHit    = s1HitBits.reduce(_ || _)
  private val s1HitWay      = priorityWay(s1HitBits)
  private val s1SelectedWay = Mux(s1CacheHit, s1HitWay, s1VictimWay)
  private val s1HitWordData = s1WayData(s1HitWay)

  private val s1IsMshrHit =
    mshrState =/= NonBlockingReadOnlyMshrState.Idle &&
      mshrTag === s1Tag &&
      mshrSet === s1Set

  private val s1SameSetAsMshr =
    mshrState =/= NonBlockingReadOnlyMshrState.Idle && mshrSet === s1Set

  private val s1VictimWayHazard =
    s1SameSetAsMshr && s1SelectedWay === mshrWay && !s1IsMshrHit

  private val s1SameSetMissHazard =
    s1SameSetAsMshr && !s1CacheHit && !s1IsMshrHit

  private val s1MshrConflict =
    s1VictimWayHazard || s1SameSetMissHazard

  private val s1ReqWordReady =
    wordReady(s1Word)

  private val s1MshrReadWord =
    readMshrWord(s1Word)

  private val s1CacheRespValid =
    s1Valid && !s1MshrConflict && s1CacheHit

  private val s1MshrRespValid =
    s1Valid && !s1MshrConflict && !s1CacheHit && s1IsMshrHit && s1ReqWordReady

  private val s1RespValid =
    s1CacheRespValid || s1MshrRespValid

  private val s1RespData =
    Mux(s1CacheHit, s1HitWordData.asTypeOf(gen), s1MshrReadWord)

  private val s1RespHit =
    s1CacheHit || s1IsMshrHit

  private val s1RespFire =
    s1RespValid && upper.resp.ready && !waitValid

  private val s1CacheRespFire =
    s1CacheRespValid && upper.resp.ready && !waitValid

  private val s1MshrRespFire =
    s1MshrRespValid && upper.resp.ready && !waitValid

  private val s1MissCandidate =
    s1Valid && !s1MshrConflict && !s1CacheHit && !s1IsMshrHit

  private val s1AllocateMiss =
    s1MissCandidate && mshrState === NonBlockingReadOnlyMshrState.Idle

  private val s1Replay =
    s1Valid && (
      s1MshrConflict ||
        (s1MissCandidate && mshrState =/= NonBlockingReadOnlyMshrState.Idle)
    )

  private val s1MshrToWait =
    s1Valid && !s1MshrConflict && !s1CacheHit && s1IsMshrHit && !s1ReqWordReady

  private val waitRespValid =
    waitValid && wordReady(waitWord)

  private val waitRespData =
    readMshrWord(waitWord)

  private val waitRespFire =
    waitRespValid && upper.resp.ready

  upper.resp.valid     := waitRespValid || (!waitValid && s1RespValid)
  upper.resp.bits.data := Mux(waitRespValid, waitRespData, s1RespData)
  upper.resp.bits.hit  := Mux(waitRespValid, waitHit, s1RespHit)
  upper.resp.bits.last := true.B

  lower.req.valid     := false.B
  lower.req.bits.addr := 0.U
  lower.resp.ready    := lowerRespReady

  private val launchValid =
    replayValid || reqPipe.io.deq.valid

  private val s1CanAcceptNew =
    !waitValid && !mshrFillCommitFire && (!s1Valid || s1RespFire)

  private val launchFire =
    launchValid && s1CanAcceptNew

  // The word address and registered request metadata advance together.
  store.io.readEnable := true.B
  store.io.readSet    := Mux(launchFire, launchSet, s1Set)
  store.io.readWord   := Mux(launchFire, launchWord, s1Word)

  reqPipe.io.deq.ready := launchFire && !replayValid

  when(launchFire && replayValid) {
    replayValid := false.B
  }

  when(waitRespFire) {
    replUpdateValid := true.B
    replUpdateSet   := waitSet
    replUpdateWay   := mshrWay
    replUpdateHit   := true.B

    waitValid := false.B
  }

  when(s1CacheRespFire) {
    replUpdateValid := true.B
    replUpdateSet   := s1Set
    replUpdateWay   := s1HitWay
    replUpdateHit   := true.B
  }

  when(s1MshrRespFire) {
    replUpdateValid := true.B
    replUpdateSet   := s1Set
    replUpdateWay   := mshrWay
    replUpdateHit   := true.B
  }

  when(s1Replay) {
    replayValid := true.B
    replayReq   := s1Req
    s1Valid     := false.B
  }

  when(s1MshrToWait) {
    waitValid := true.B
    waitReq   := s1Req
    waitSet   := s1Set
    waitWord  := s1Word
    waitHit   := true.B
    s1Valid   := false.B
  }

  when(s1AllocateMiss) {
    replUpdateValid := true.B
    replUpdateSet   := s1Set
    replUpdateWay   := s1VictimWay
    replUpdateHit   := false.B

    mshrTag     := s1Tag
    mshrSet     := s1Set
    mshrWay     := s1VictimWay
    mshrCw      := s1Word
    mshrReqSent := false.B

    fillValid := VecInit(Seq.fill(p.wordsPerLine)(false.B))

    waitValid := true.B
    waitReq   := s1Req
    waitSet   := s1Set
    waitWord  := s1Word
    waitHit   := false.B

    mshrState := NonBlockingReadOnlyMshrState.Fill
    reqOffset := s1Word

    s1Valid := false.B
  }

  when(s1RespFire && !launchFire) {
    s1Valid := false.B
  }

  when(launchFire) {
    s1Valid     := true.B
    s1Req       := launchReq
    s1Tag       := launchTag
    s1Set       := launchSet
    s1Word      := launchWord
    s1VictimWay := s0VictimWay
    s1WayMeta   := s0WayMeta
  }

  switch(mshrState) {
    is(NonBlockingReadOnlyMshrState.Fill) {
      lower.req.valid     := !mshrReqSent
      lower.req.bits.addr := addr.lineAddr(mshrTag, mshrSet, mshrCw)

      when(lower.req.fire) {
        mshrReqSent := true.B
      }

      when(mshrFillArriving) {
        storeDataWriteValid := true.B
        storeDataWriteSet   := mshrSet
        storeDataWriteWord  := currentRespWord
        storeDataWriteWay   := mshrWay
        storeDataWriteData  := lower.resp.bits.data.asUInt

        fillData(reqOffset)  := lower.resp.bits.data
        fillValid(reqOffset) := true.B
        reqOffset            := line.wrapWord(reqOffset)

        when(lower.resp.bits.last) {
          storeMetaWriteValid := true.B
          storeMetaWriteSet   := mshrSet
          storeMetaWriteWay   := mshrWay
          storeMetaWriteMeta  := makeMeta(mshrTag, true.B)

          mshrState   := NonBlockingReadOnlyMshrState.Idle
          mshrReqSent := false.B
        }
      }
    }
  }
}
