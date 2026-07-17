package vcache

import chisel3._
import chisel3.util.Cat

class CacheMeta(p: CacheParams) extends Bundle {
  val tag   = UInt(p.tagWidth.W)
  val valid = Bool()
  val dirty = Bool()
}

class CacheStore[T <: Data](gen: T, p: CacheParams) extends Module {
  override def desiredName: String =
    s"cache_store_${p.addrWidth}x${p.dataWidth}x${p.wordsPerLine}x${p.numSets}x${p.numWays}"

  val io = IO(new Bundle {
    val readSet = Input(UInt(p.setWidth.W))

    val wayData = Output(Vec(p.numWays, UInt(p.lineWidth.W)))
    val wayMeta = Output(Vec(p.numWays, new CacheMeta(p)))

    val writeValid = Input(Bool())
    val writeSet   = Input(UInt(p.setWidth.W))
    val writeWay   = Input(UInt(p.wayWidth.W))
    val writeData  = Input(UInt(p.lineWidth.W))
    val writeMeta  = Input(new CacheMeta(p))

    val victimSet = Input(UInt(p.setWidth.W))
    val victimWay = Output(UInt(p.wayWidth.W))

    val replUpdateValid = Input(Bool())
    val replUpdateSet   = Input(UInt(p.setWidth.W))
    val replUpdateWay   = Input(UInt(p.wayWidth.W))
    val replUpdateHit   = Input(Bool())
  })

  private val dataArray = Seq.fill(p.numWays)(Mem(p.numSets, UInt(p.lineWidth.W)))

  private val metaArray = RegInit(VecInit(Seq.fill(p.numWays) {
    VecInit(Seq.fill(p.numSets)(0.U.asTypeOf(new CacheMeta(p))))
  }))

  private val replStates = Seq.fill(p.numSets)(p.replPolicy.build(p.numWays))

  for (way <- 0 until p.numWays) {
    io.wayData(way) := dataArray(way).read(io.readSet)
    io.wayMeta(way) := metaArray(way)(io.readSet)
  }

  for (way <- 0 until p.numWays)
    when(io.writeValid && io.writeWay === way.U) {
      dataArray(way).write(io.writeSet, io.writeData)
      metaArray(way)(io.writeSet) := io.writeMeta
    }

  private val victimVec = Wire(Vec(p.numSets, UInt(p.wayWidth.W)))

  for (set <- 0 until p.numSets) {
    victimVec(set) := replStates(set).getVictim()

    when(io.replUpdateValid && io.replUpdateSet === set.U) {
      replStates(set).update(io.replUpdateWay, io.replUpdateHit)
    }
  }

  io.victimWay := victimVec(io.victimSet)
}

/** Word-addressed synchronous storage for a read-only cache.
  *
  * Reading only the requested word avoids the severe width waste of mapping a
  * shallow 512-bit-wide line array into FPGA block RAM.  Metadata remains
  * asynchronously readable so tag lookup and the one-cycle hit latency stay
  * unchanged.
  */
class BramReadOnlyCacheStore[T <: Data](gen: T, p: CacheParams) extends Module {
  require(p.access == CacheAccess.ReadOnly)

  override def desiredName: String =
    s"bram_read_only_cache_store_${p.addrWidth}x${p.dataWidth}x${p.wordsPerLine}x${p.numSets}x${p.numWays}"

  val io = IO(new Bundle {
    val readEnable = Input(Bool())
    val readSet    = Input(UInt(p.setWidth.W))
    val readWord   = Input(UInt(p.wordWidth.W))

    val wayData = Output(Vec(p.numWays, UInt(p.dataWidth.W)))
    val wayMeta = Output(Vec(p.numWays, new CacheMeta(p)))

    val dataWriteValid = Input(Bool())
    val dataWriteSet   = Input(UInt(p.setWidth.W))
    val dataWriteWord  = Input(UInt(p.wordWidth.W))
    val dataWriteWay   = Input(UInt(p.wayWidth.W))
    val dataWriteData  = Input(UInt(p.dataWidth.W))

    val metaWriteValid = Input(Bool())
    val metaWriteSet   = Input(UInt(p.setWidth.W))
    val metaWriteWay   = Input(UInt(p.wayWidth.W))
    val metaWriteMeta  = Input(new CacheMeta(p))

    val victimSet = Input(UInt(p.setWidth.W))
    val victimWay = Output(UInt(p.wayWidth.W))

    val replUpdateValid = Input(Bool())
    val replUpdateSet   = Input(UInt(p.setWidth.W))
    val replUpdateWay   = Input(UInt(p.wayWidth.W))
    val replUpdateHit   = Input(Bool())
  })

  private val depth = p.numSets * p.wordsPerLine

  private def wordAddress(set: UInt, word: UInt): UInt = {
    val fields = Seq(
      Option.when(p.setIndexWidth > 0)(set(p.setIndexWidth - 1, 0)),
      Option.when(p.wordOffsetWidth > 0)(word(p.wordOffsetWidth - 1, 0)),
    ).flatten

    if (fields.isEmpty) 0.U else Cat(fields)
  }

  private val readAddress = wordAddress(io.readSet, io.readWord)
  private val dataWriteAddress = wordAddress(io.dataWriteSet, io.dataWriteWord)

  private val dataArray = Seq.fill(p.numWays) {
    SyncReadMem(depth, UInt(p.dataWidth.W), SyncReadMem.WriteFirst)
  }

  private val metaArray = RegInit(VecInit(Seq.fill(p.numWays) {
    VecInit(Seq.fill(p.numSets)(0.U.asTypeOf(new CacheMeta(p))))
  }))

  private val replStates = Seq.fill(p.numSets)(p.replPolicy.build(p.numWays))

  for (way <- 0 until p.numWays) {
    io.wayData(way) := dataArray(way).read(readAddress, io.readEnable)
    io.wayMeta(way) := metaArray(way)(io.readSet)

    when(io.dataWriteValid && io.dataWriteWay === way.U) {
      dataArray(way).write(dataWriteAddress, io.dataWriteData)
    }

    when(io.metaWriteValid && io.metaWriteWay === way.U) {
      metaArray(way)(io.metaWriteSet) := io.metaWriteMeta
    }
  }

  private val victimVec = Wire(Vec(p.numSets, UInt(p.wayWidth.W)))

  for (set <- 0 until p.numSets) {
    victimVec(set) := replStates(set).getVictim()

    when(io.replUpdateValid && io.replUpdateSet === set.U) {
      replStates(set).update(io.replUpdateWay, io.replUpdateHit)
    }
  }

  io.victimWay := victimVec(io.victimSet)
}
