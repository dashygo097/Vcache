package vcache.nonblocking

import vcache._
import vutils.buf.Buf
import chisel3._
import chisel3.util.{ PriorityEncoder, Queue, switch, is }

object NonBlockingMshrState extends ChiselEnum {
  val Idle, Writeback, Fill = Value
}

class NonBlockingCache[T <: Data](gen: T, p: CacheParams) extends Module {
  require(p.missMode == CacheMissMode.NonBlocking)
  require(gen.getWidth == p.dataWidth)

  override def desiredName: String =
    s"nonblocking_cache_${p.addrWidth}x${p.dataWidth}x${p.wordsPerLine}x${p.numSets}x${p.numWays}"

  val upper = IO(Flipped(new CachePortIO(gen, p)))
  val lower = IO(new CachePortIO(gen, p))

  private val addr  = new CacheAddress(p)
  private val line  = new CacheLineOps(gen, p)

  private def makeMeta(tag: UInt, valid: Bool, dirty: Bool): CacheMeta = {
    val meta = Wire(new CacheMeta(p))
    meta.tag   := tag
    meta.valid := valid
    meta.dirty := dirty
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

  private val reqPipe = Module(new Queue(new CacheReq(gen, p), 4, pipe = true, flow = true))

  reqPipe.io.enq.valid := upper.req.valid
  reqPipe.io.enq.bits  := upper.req.bits
  upper.req.ready      := reqPipe.io.enq.ready

  reqPipe.io.deq.ready := false.B

  private val replayValid = RegInit(false.B)
  private val replayReq   = RegInit(0.U.asTypeOf(new CacheReq(gen, p)))

  private val s1Valid     = RegInit(false.B)
  private val s1Req       = RegInit(0.U.asTypeOf(new CacheReq(gen, p)))
  private val s1Tag       = RegInit(0.U(p.tagWidth.W))
  private val s1Set       = RegInit(0.U(p.setWidth.W))
  private val s1Word      = RegInit(0.U(p.wordWidth.W))
  private val s1WayData   = Reg(Vec(p.numWays, UInt(p.lineWidth.W)))
  private val s1WayMeta   = Reg(Vec(p.numWays, new CacheMeta(p)))

  private val waitValid     = RegInit(false.B)
  private val waitReq       = RegInit(0.U.asTypeOf(new CacheReq(gen, p)))
  private val waitTag       = RegInit(0.U(p.tagWidth.W))
  private val waitSet       = RegInit(0.U(p.setWidth.W))
  private val waitWord      = RegInit(0.U(p.wordWidth.W))
  private val waitHit       = RegInit(false.B)
  private val waitWriteDone = RegInit(false.B)

  private val mshrState     = RegInit(NonBlockingMshrState.Idle)
  private val mshrReqSent   = RegInit(false.B)
  private val mshrTag       = RegInit(0.U(p.tagWidth.W))
  private val mshrSet       = RegInit(0.U(p.setWidth.W))
  private val mshrWay       = RegInit(0.U(p.wayWidth.W))
  private val mshrVictimTag = RegInit(0.U(p.tagWidth.W))
  private val mshrCw        = RegInit(0.U(p.wordWidth.W))
  private val mshrDirty     = RegInit(false.B)

  private val reqOffset     = RegInit(0.U(p.wordWidth.W))
  private val wbDoneSending = RegInit(false.B)
  private val wbData        = Reg(Vec(p.wordsPerLine, gen))

  private val fillValid     = RegInit(VecInit(Seq.fill(p.wordsPerLine)(false.B)))
  private val fillData      = RegInit(VecInit(Seq.fill(p.wordsPerLine)(0.U.asTypeOf(gen))))
  private val fillDirtyStrb = RegInit(VecInit(Seq.fill(p.wordsPerLine)(0.U(p.dataBytes.W))))

  private val lastWriteValid = RegInit(false.B)
  private val lastWriteSet   = RegInit(0.U(p.setWidth.W))
  private val lastWriteWay   = RegInit(0.U(p.wayWidth.W))
  private val lastWriteData  = RegInit(0.U(p.lineWidth.W))
  private val lastWriteMeta  = RegInit(0.U.asTypeOf(new CacheMeta(p)))

  private val cpuWriteToMshrValid = WireDefault(false.B)
  private val cpuWriteToMshrWord  = WireDefault(0.U(p.wordWidth.W))
  private val cpuWriteToMshrData  = WireDefault(0.U.asTypeOf(gen))
  private val cpuWriteToMshrStrb  = WireDefault(0.U(p.dataBytes.W))

  private val storeWriteValid = WireDefault(false.B)
  private val storeWriteSet   = WireDefault(0.U(p.setWidth.W))
  private val storeWriteWay   = WireDefault(0.U(p.wayWidth.W))
  private val storeWriteData  = WireDefault(0.U(p.lineWidth.W))
  private val storeWriteMeta  = WireDefault(0.U.asTypeOf(new CacheMeta(p)))

  private val replUpdateValid = WireDefault(false.B)
  private val replUpdateSet   = WireDefault(0.U(p.setWidth.W))
  private val replUpdateWay   = WireDefault(0.U(p.wayWidth.W))
  private val replUpdateHit   = WireDefault(false.B)

  private val lowerRespReady = mshrState === NonBlockingMshrState.Writeback ||
    mshrState === NonBlockingMshrState.Fill

  private val mshrFillArriving =
    mshrState === NonBlockingMshrState.Fill && lower.resp.valid && lowerRespReady

  private val mshrFillCommitFire =
    mshrFillArriving && lower.resp.bits.last

  private val currentRespWord = reqOffset

  private def wordReady(word: UInt): Bool = {
    val arriving =
      mshrFillArriving && currentRespWord === word

    fillValid(word) || fillDirtyStrb(word) === line.fullStrb || arriving
  }

  private def readMshrWord(word: UInt): T = {
    val arriving =
      mshrFillArriving && currentRespWord === word

    val merged = line
      .applyStrb(
        fillData(word).asUInt,
        lower.resp.bits.data.asUInt,
        ~fillDirtyStrb(word)
      )
      .asTypeOf(gen)

    Mux(arriving, merged, fillData(word))
  }

  private val launchReq = Wire(new CacheReq(gen, p))

  launchReq := Mux(replayValid, replayReq, reqPipe.io.deq.bits)

  private val launchTag  = addr.tag(launchReq.addr)
  private val launchSet  = addr.set(launchReq.addr)
  private val launchWord = addr.word(launchReq.addr)

  private val launchFire = Wire(Bool())

  private val storeReadSet = Mux(launchFire, launchSet, s1Set)
  private val dataStageSet =
    if (p.lineDataBackend.readLatency == 0) launchSet else s1Set
  private val metaStageSet =
    if (p.metaBackend.readLatency == 0) launchSet else s1Set

  private val storeRawData = Wire(Vec(p.numWays, UInt(p.lineWidth.W)))
  private val storeRawMeta = Wire(Vec(p.numWays, new CacheMeta(p)))
  private val storeWayData = Wire(Vec(p.numWays, UInt(p.lineWidth.W)))
  private val storeWayMeta = Wire(Vec(p.numWays, new CacheMeta(p)))

  private val dataStore = Seq.fill(p.numWays) {
    Module(new Buf(UInt(p.lineWidth.W), p.numSets, readPorts = 1, writePorts = 1, backend = p.lineDataBackend))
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
    dataStore(way).io.read(0).addr := storeReadSet
    storeRawData(way)              := dataStore(way).io.read(0).data

    metaStore(way).io.read(0).en   := true.B
    metaStore(way).io.read(0).addr := storeReadSet
    storeRawMeta(way)              := metaStore(way).io.read(0).data
    storeRawMeta(way).valid := {
      val validNow = metaValid(way)(storeReadSet)
      if (p.metaBackend.readLatency == 0) validNow else RegNext(validNow, false.B)
    }

    dataStore(way).io.write(0).en   := storeWriteValid && storeWriteWay === way.U
    dataStore(way).io.write(0).addr := storeWriteSet
    dataStore(way).io.write(0).data := storeWriteData

    metaStore(way).io.write(0).en   := storeWriteValid && storeWriteWay === way.U
    metaStore(way).io.write(0).addr := storeWriteSet
    metaStore(way).io.write(0).data := storeWriteMeta

    when(storeWriteValid && storeWriteWay === way.U) {
      metaValid(way)(storeWriteSet) := storeWriteMeta.valid
    }

    val currentDataWriteForward =
      storeWriteValid && storeWriteSet === dataStageSet && storeWriteWay === way.U

    val lastDataWriteForward =
      lastWriteValid && lastWriteSet === dataStageSet && lastWriteWay === way.U

    val currentMetaWriteForward =
      storeWriteValid && storeWriteSet === metaStageSet && storeWriteWay === way.U

    val lastMetaWriteForward =
      lastWriteValid && lastWriteSet === metaStageSet && lastWriteWay === way.U

    storeWayData(way) := Mux(
      currentDataWriteForward,
      storeWriteData,
      Mux(lastDataWriteForward, lastWriteData, storeRawData(way))
    )

    storeWayMeta(way) := Mux(
      currentMetaWriteForward,
      storeWriteMeta,
      Mux(lastMetaWriteForward, lastWriteMeta, storeRawMeta(way))
    )
  }

  for (set <- 0 until p.numSets) {
    victimVec(set) := replStates(set).getVictim()

    when(replUpdateValid && replUpdateSet === set.U) {
      replStates(set).update(replUpdateWay, replUpdateHit)
    }
  }

  private val s1StageData = Wire(Vec(p.numWays, UInt(p.lineWidth.W)))
  private val s1StageMeta = Wire(Vec(p.numWays, new CacheMeta(p)))

  for (way <- 0 until p.numWays) {
    s1StageData(way) :=
      (if (p.lineDataBackend.readLatency == 0) s1WayData(way) else storeWayData(way))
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

  private val s1SelectedWay    = Mux(s1CacheHit, s1HitWay, s1VictimWay)
  private val s1HitLineData    = s1StageData(s1HitWay)
  private val s1VictimLineData = s1StageData(s1VictimWay)
  private val s1VictimMeta     = s1StageMeta(s1VictimWay)

  private val s1IsMshrHit =
    mshrState =/= NonBlockingMshrState.Idle &&
      mshrTag === s1Tag &&
      mshrSet === s1Set

  private val s1SameSetAsMshr =
    mshrState =/= NonBlockingMshrState.Idle && mshrSet === s1Set

  private val s1VictimWayHazard =
    s1SameSetAsMshr && s1SelectedWay === mshrWay && !s1IsMshrHit

  private val s1SameSetMissHazard =
    s1SameSetAsMshr && !s1CacheHit && !s1IsMshrHit

  private val s1MshrConflict =
    s1VictimWayHazard || s1SameSetMissHazard

  private val s1IsRead  = s1Req.cmd === CacheCommand.Read
  private val s1IsWrite = s1Req.cmd === CacheCommand.Write

  private val s1UpdatedHitLine =
    line.updateWord(s1HitLineData, s1Word, s1Req.data, s1Req.strb)

  private val s1ReqWordReady =
    wordReady(s1Word)

  private val s1MshrReadWord =
    readMshrWord(s1Word)

  private val s1CacheReadRespValid =
    s1Valid && !s1MshrConflict && s1CacheHit && s1IsRead

  private val s1CacheWriteRespValid =
    s1Valid && !s1MshrConflict && s1CacheHit && s1IsWrite && !mshrFillCommitFire

  private val s1MshrReadRespValid =
    s1Valid && !s1MshrConflict && !s1CacheHit && s1IsMshrHit && s1IsRead && s1ReqWordReady

  private val s1MshrWriteRespValid =
    s1Valid && !s1MshrConflict && !s1CacheHit && s1IsMshrHit && s1IsWrite

  private val s1RespValid =
    s1CacheReadRespValid ||
      s1CacheWriteRespValid ||
      s1MshrReadRespValid ||
      s1MshrWriteRespValid

  private val s1RespData = Mux(
    s1IsRead,
    Mux(s1CacheHit, line.extractWord(s1HitLineData, s1Word), s1MshrReadWord),
    0.U.asTypeOf(gen)
  )

  private val s1RespHit =
    s1CacheHit || s1IsMshrHit

  private val s1RespFire =
    s1RespValid && upper.resp.ready && !waitValid

  private val s1CacheReadRespFire =
    s1CacheReadRespValid && upper.resp.ready && !waitValid

  private val s1CacheWriteRespFire =
    s1CacheWriteRespValid && upper.resp.ready && !waitValid

  private val s1MshrReadRespFire =
    s1MshrReadRespValid && upper.resp.ready && !waitValid

  private val s1MshrWriteRespFire =
    s1MshrWriteRespValid && upper.resp.ready && !waitValid

  private val s1MissCandidate =
    s1Valid && !s1MshrConflict && !s1CacheHit && !s1IsMshrHit

  private val s1AllocateMiss =
    s1MissCandidate && mshrState === NonBlockingMshrState.Idle

  private val s1Replay =
    s1Valid && (
      s1MshrConflict ||
        (s1MissCandidate && mshrState =/= NonBlockingMshrState.Idle)
    )

  private val s1MshrReadToWait =
    s1Valid && !s1MshrConflict && !s1CacheHit && s1IsMshrHit && s1IsRead && !s1ReqWordReady

  private val s1MshrWriteToWait =
    s1MshrWriteRespValid && !upper.resp.ready && !waitValid

  private val waitIsRead  = waitReq.cmd === CacheCommand.Read
  private val waitIsWrite = waitReq.cmd === CacheCommand.Write

  private val waitReadRespValid =
    waitValid && waitIsRead && wordReady(waitWord)

  private val waitWriteApply =
    waitValid && waitIsWrite && !waitWriteDone

  private val waitWriteRespValid =
    waitValid && waitIsWrite && (waitWriteDone || waitWriteApply)

  private val waitRespValid =
    waitReadRespValid || waitWriteRespValid

  private val waitRespData =
    Mux(waitIsRead, readMshrWord(waitWord), 0.U.asTypeOf(gen))

  private val waitRespFire =
    waitRespValid && upper.resp.ready

  upper.resp.valid     := waitRespValid || (!waitValid && s1RespValid)
  upper.resp.bits.data := Mux(waitRespValid, waitRespData, s1RespData)
  upper.resp.bits.hit  := Mux(waitRespValid, waitHit, s1RespHit)
  upper.resp.bits.last := true.B

  lower.req.valid     := false.B
  lower.req.bits.cmd  := CacheCommand.Read
  lower.req.bits.addr := 0.U
  lower.req.bits.data := 0.U.asTypeOf(gen)
  lower.req.bits.strb := 0.U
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

  when(waitWriteApply) {
    cpuWriteToMshrValid := true.B
    cpuWriteToMshrWord  := waitWord
    cpuWriteToMshrData  := waitReq.data
    cpuWriteToMshrStrb  := waitReq.strb
    waitWriteDone       := true.B
  }

  when(waitRespFire) {
    replUpdateValid := true.B
    replUpdateSet   := waitSet
    replUpdateWay   := mshrWay
    replUpdateHit   := true.B

    waitValid     := false.B
    waitWriteDone := false.B
  }

  when(s1CacheReadRespFire) {
    replUpdateValid := true.B
    replUpdateSet   := s1Set
    replUpdateWay   := s1HitWay
    replUpdateHit   := true.B
  }

  when(s1CacheWriteRespFire) {
    storeWriteValid := true.B
    storeWriteSet   := s1Set
    storeWriteWay   := s1HitWay
    storeWriteData  := s1UpdatedHitLine
    storeWriteMeta  := makeMeta(s1Tag, true.B, true.B)

    lastWriteValid := true.B
    lastWriteSet   := s1Set
    lastWriteWay   := s1HitWay
    lastWriteData  := s1UpdatedHitLine
    lastWriteMeta  := makeMeta(s1Tag, true.B, true.B)

    replUpdateValid := true.B
    replUpdateSet   := s1Set
    replUpdateWay   := s1HitWay
    replUpdateHit   := true.B
  }

  when(s1MshrReadRespFire) {
    replUpdateValid := true.B
    replUpdateSet   := s1Set
    replUpdateWay   := mshrWay
    replUpdateHit   := true.B
  }

  when(s1MshrWriteRespValid && !waitValid) {
    cpuWriteToMshrValid := true.B
    cpuWriteToMshrWord  := s1Word
    cpuWriteToMshrData  := s1Req.data
    cpuWriteToMshrStrb  := s1Req.strb
  }

  when(s1MshrWriteRespFire) {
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

  when(s1MshrReadToWait) {
    waitValid     := true.B
    waitReq       := s1Req
    waitTag       := s1Tag
    waitSet       := s1Set
    waitWord      := s1Word
    waitHit       := true.B
    waitWriteDone := false.B
    s1Valid       := false.B
  }

  when(s1MshrWriteToWait) {
    waitValid     := true.B
    waitReq       := s1Req
    waitTag       := s1Tag
    waitSet       := s1Set
    waitWord      := s1Word
    waitHit       := true.B
    waitWriteDone := true.B
    s1Valid       := false.B
  }

  when(s1AllocateMiss) {
    replUpdateValid := true.B
    replUpdateSet   := s1Set
    replUpdateWay   := s1VictimWay
    replUpdateHit   := false.B

    mshrTag       := s1Tag
    mshrSet       := s1Set
    mshrWay       := s1VictimWay
    mshrVictimTag := s1VictimMeta.tag
    mshrCw        := s1Word
    mshrDirty     := s1IsWrite
    mshrReqSent   := false.B

    fillValid     := VecInit(Seq.fill(p.wordsPerLine)(false.B))
    fillDirtyStrb := VecInit(Seq.fill(p.wordsPerLine)(0.U(p.dataBytes.W)))

    waitValid     := true.B
    waitReq       := s1Req
    waitTag       := s1Tag
    waitSet       := s1Set
    waitWord      := s1Word
    waitHit       := false.B
    waitWriteDone := s1IsWrite

    when(s1IsWrite) {
      cpuWriteToMshrValid := true.B
      cpuWriteToMshrWord  := s1Word
      cpuWriteToMshrData  := s1Req.data
      cpuWriteToMshrStrb  := s1Req.strb
    }

    when(s1VictimMeta.valid && s1VictimMeta.dirty) {
      mshrState     := NonBlockingMshrState.Writeback
      wbData        := line.lineToVec(s1VictimLineData)
      reqOffset     := 0.U
      wbDoneSending := false.B
    }.otherwise {
      mshrState := NonBlockingMshrState.Fill
      reqOffset := s1Word
    }

    when(lastWriteValid && lastWriteSet === s1Set && lastWriteWay === s1VictimWay) {
      lastWriteValid := false.B
    }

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

    if (p.lineDataBackend.readLatency == 0) {
      s1WayData := storeWayData
    }

    if (p.metaBackend.readLatency == 0) {
      s1WayMeta := storeWayMeta
    }
  }

  when(cpuWriteToMshrValid) {
    mshrDirty := true.B
  }

  private val finalLine = Wire(Vec(p.wordsPerLine, gen))

  for (i <- 0 until p.wordsPerLine) {
    val isResp = mshrFillArriving && currentRespWord === i.U
    val isCpu  = cpuWriteToMshrValid && cpuWriteToMshrWord === i.U

    val oldWord = fillData(i).asUInt
    val memWord = lower.resp.bits.data.asUInt
    val cpuWord = cpuWriteToMshrData.asUInt

    val withMem  = line.applyStrb(oldWord, memWord, ~fillDirtyStrb(i))
    val withCpu  = line.applyStrb(oldWord, cpuWord, cpuWriteToMshrStrb)
    val withBoth = line.applyStrb(
      line.applyStrb(oldWord, memWord, ~fillDirtyStrb(i)),
      cpuWord,
      cpuWriteToMshrStrb
    )

    finalLine(i) := Mux(
      isResp && isCpu,
      withBoth.asTypeOf(gen),
      Mux(
        isResp,
        withMem.asTypeOf(gen),
        Mux(isCpu, withCpu.asTypeOf(gen), fillData(i))
      )
    )
  }

  for (i <- 0 until p.wordsPerLine) {
    val isResp = mshrFillArriving && currentRespWord === i.U
    val isCpu  = cpuWriteToMshrValid && cpuWriteToMshrWord === i.U

    when(isResp && isCpu) {
      fillData(i) := line
        .applyStrb(
          line.applyStrb(fillData(i).asUInt, lower.resp.bits.data.asUInt, ~fillDirtyStrb(i)),
          cpuWriteToMshrData.asUInt,
          cpuWriteToMshrStrb
        )
        .asTypeOf(gen)

      fillValid(i)     := true.B
      fillDirtyStrb(i) := fillDirtyStrb(i) | cpuWriteToMshrStrb
    }.elsewhen(isResp) {
      fillData(i) := line
        .applyStrb(fillData(i).asUInt, lower.resp.bits.data.asUInt, ~fillDirtyStrb(i))
        .asTypeOf(gen)

      fillValid(i) := true.B
    }.elsewhen(isCpu) {
      fillData(i) := line
        .applyStrb(fillData(i).asUInt, cpuWriteToMshrData.asUInt, cpuWriteToMshrStrb)
        .asTypeOf(gen)

      fillDirtyStrb(i) := fillDirtyStrb(i) | cpuWriteToMshrStrb
    }
  }

  switch(mshrState) {
    is(NonBlockingMshrState.Writeback) {
      lower.req.valid     := !wbDoneSending
      lower.req.bits.cmd  := CacheCommand.Write
      lower.req.bits.addr := addr.lineAddr(mshrVictimTag, mshrSet, reqOffset)
      lower.req.bits.data := wbData(reqOffset)
      lower.req.bits.strb := line.fullStrb

      when(lower.req.fire) {
        when(reqOffset === line.lastWord) {
          wbDoneSending := true.B
        }

        reqOffset := line.wrapWord(reqOffset)
      }

      when(lower.resp.fire && lower.resp.bits.last) {
        mshrState   := NonBlockingMshrState.Fill
        mshrReqSent := false.B
        reqOffset   := mshrCw
      }
    }

    is(NonBlockingMshrState.Fill) {
      lower.req.valid     := !mshrReqSent
      lower.req.bits.cmd  := CacheCommand.Read
      lower.req.bits.addr := addr.lineAddr(mshrTag, mshrSet, mshrCw)
      lower.req.bits.data := 0.U.asTypeOf(gen)
      lower.req.bits.strb := 0.U

      when(lower.req.fire) {
        mshrReqSent := true.B
      }

      when(mshrFillArriving) {
        reqOffset := line.wrapWord(reqOffset)

        when(lower.resp.bits.last) {
          val committedLine = line.vecToLine(finalLine)
          val committedMeta = makeMeta(
            mshrTag,
            true.B,
            mshrDirty || cpuWriteToMshrValid
          )

          storeWriteValid := true.B
          storeWriteSet   := mshrSet
          storeWriteWay   := mshrWay
          storeWriteData  := committedLine
          storeWriteMeta  := committedMeta

          lastWriteValid := true.B
          lastWriteSet   := mshrSet
          lastWriteWay   := mshrWay
          lastWriteData  := committedLine
          lastWriteMeta  := committedMeta

          mshrState   := NonBlockingMshrState.Idle
          mshrReqSent := false.B
        }
      }
    }
  }
}
