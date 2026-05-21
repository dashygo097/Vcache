package vcache

import chisel3._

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
