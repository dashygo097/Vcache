package vcache.nonblocking

import vcache._
import vutils.buf.Buf
import chisel3._
import chisel3.util.{ Cat, PriorityEncoder, Queue, is, switch }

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
  private val s1WayData   = Reg(Vec(p.numWays, UInt(p.dataWidth.W)))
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

  private val launchFire = Wire(Bool())

  private val depth = p.numSets * p.wordsPerLine

  private def wordAddress(set: UInt, word: UInt): UInt = {
    val fields = Seq(
      Option.when(p.setIndexWidth > 0)(set(p.setIndexWidth - 1, 0)),
      Option.when(p.wordOffsetWidth > 0)(word(p.wordOffsetWidth - 1, 0)),
    ).flatten

    if (fields.isEmpty) 0.U else Cat(fields)
  }

  private val readSet  = Mux(launchFire, launchSet, s1Set)
  private val readWord = Mux(launchFire, launchWord, s1Word)
  private val readAddr = wordAddress(readSet, readWord)
  private val writeAddr = wordAddress(storeDataWriteSet, storeDataWriteWord)
  private val metaStageSet =
    if (p.metaBackend.readLatency == 0) launchSet else s1Set

  private val storeRawData = Wire(Vec(p.numWays, UInt(p.dataWidth.W)))
  private val storeRawMeta = Wire(Vec(p.numWays, new CacheMeta(p)))
  private val storeWayData = Wire(Vec(p.numWays, UInt(p.dataWidth.W)))
  private val storeWayMeta = Wire(Vec(p.numWays, new CacheMeta(p)))

  private val dataStore = Seq.fill(p.numWays) {
    Module(new Buf(UInt(p.dataWidth.W), depth, readPorts = 1, writePorts = 1, backend = p.readOnlyWordDataBackend))
  }

  private val metaStore = Seq.fill(p.numWays) {
    Module(new Buf(new CacheMeta(p), p.numSets, readPorts = 1, writePorts = 1, backend = p.metaBackend))
  }

  private val metaValid = RegInit(VecInit(Seq.fill(p.numWays) {
    VecInit(Seq.fill(p.numSets)(false.B))
  }))

  private val replStates = Seq.fill(p.numSets)(p.replPolicy.build(p.numWays))
  private val victimVec  = Wire(Vec(p.numSets, UInt(p.wayWidth.W)))

  for (way <- 0 until p.numWays) {
    dataStore(way).io.read(0).en   := true.B
    dataStore(way).io.read(0).addr := readAddr
    storeRawData(way)              := dataStore(way).io.read(0).data

    metaStore(way).io.read(0).en   := true.B
    metaStore(way).io.read(0).addr := readSet
    storeRawMeta(way)              := metaStore(way).io.read(0).data
    storeRawMeta(way).valid := {
      val validNow = metaValid(way)(readSet)
      if (p.metaBackend.readLatency == 0) validNow else RegNext(validNow, false.B)
    }

    dataStore(way).io.write(0).en   := storeDataWriteValid && storeDataWriteWay === way.U
    dataStore(way).io.write(0).addr := writeAddr
    dataStore(way).io.write(0).data := storeDataWriteData

    metaStore(way).io.write(0).en   := storeMetaWriteValid && storeMetaWriteWay === way.U
    metaStore(way).io.write(0).addr := storeMetaWriteSet
    metaStore(way).io.write(0).data := storeMetaWriteMeta

    when(storeMetaWriteValid && storeMetaWriteWay === way.U) {
      metaValid(way)(storeMetaWriteSet) := storeMetaWriteMeta.valid
    }

    val currentWriteForward =
      storeMetaWriteValid && storeMetaWriteSet === metaStageSet && storeMetaWriteWay === way.U

    storeWayData(way) := storeRawData(way)
    storeWayMeta(way) := Mux(currentWriteForward, storeMetaWriteMeta, storeRawMeta(way))
  }

  for (set <- 0 until p.numSets) {
    victimVec(set) := replStates(set).getVictim()

    when(replUpdateValid && replUpdateSet === set.U) {
      replStates(set).update(replUpdateWay, replUpdateHit)
    }
  }

  private val s1StageData = Wire(Vec(p.numWays, UInt(p.dataWidth.W)))
  private val s1StageMeta = Wire(Vec(p.numWays, new CacheMeta(p)))

  for (way <- 0 until p.numWays) {
    s1StageData(way) :=
      (if (p.readOnlyWordDataBackend.readLatency == 0) s1WayData(way) else storeWayData(way))
    s1StageMeta(way) :=
      (if (p.metaBackend.readLatency == 0) s1WayMeta(way) else storeWayMeta(way))
  }

  private val s1HitBits = (0 until p.numWays).map { way =>
    s1StageMeta(way).valid && s1StageMeta(way).tag === s1Tag
  }

  private val s1InvalidBits = (0 until p.numWays).map { way =>
    !s1StageMeta(way).valid
  }

  private val s1CacheHit    = s1HitBits.reduce(_ || _)
  private val s1HitWay      = priorityWay(s1HitBits)
  private val s1HasInvalid  = s1InvalidBits.reduce(_ || _)
  private val s1InvalidWay  = priorityWay(s1InvalidBits)
  private val s1VictimWay   = Mux(s1HasInvalid, s1InvalidWay, victimVec(s1Set))
  private val s1SelectedWay = Mux(s1CacheHit, s1HitWay, s1VictimWay)
  private val s1HitWordData = s1StageData(s1HitWay)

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

  launchFire := launchValid && s1CanAcceptNew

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
    s1Valid := true.B
    s1Req   := launchReq
    s1Tag   := launchTag
    s1Set   := launchSet
    s1Word  := launchWord

    if (p.readOnlyWordDataBackend.readLatency == 0) {
      s1WayData := storeWayData
    }

    if (p.metaBackend.readLatency == 0) {
      s1WayMeta := storeWayMeta
    }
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
