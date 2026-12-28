package testchipip.test

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.diplomacy._
import freechips.rocketchip.devices.tilelink.{DevNullParams, TLTestRAM, TLROM, TLError}
import freechips.rocketchip.subsystem.CacheBlockBytes
import freechips.rocketchip.tilelink._
import freechips.rocketchip.unittest._
import freechips.rocketchip.util._
import scala.math.max
import scala.util.Random

// TODO UnitTests should reside with the sub-projects
import testchipip.iceblk._
import testchipip.serdes._
import testchipip.soc._
import testchipip.spi._
import testchipip.util._
import testchipip.tsi._
import testchipip.ctc._
class BlockDeviceTrackerTestDriver(nSectors: Int)(implicit p: Parameters)
    extends LazyModule with HasBlockDeviceParameters {
  val bdParams = p(BlockDeviceKey).get
  val node = TLClientNode(Seq(TLMasterPortParameters.v1(Seq(TLClientParameters(
    name = "blkdev-testdriver", sourceId = IdRange(0, 1))))))

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) {
    val io = IO(new Bundle {
      val start = Input(Bool())
      val finished = Output(Bool())
      val front = new BlockDeviceTrackerIO
    })

    val req = io.front.req
    val complete = io.front.complete
    val (tl, edge) = node.out(0)

    val (s_start :: s_bdev_write_req :: s_bdev_write_complete ::
         s_bdev_read_req :: s_bdev_read_complete ::
         s_mem_read_req :: s_mem_read_resp :: s_done :: Nil) = Enum(8)
    val state = RegInit(s_start)

    when (io.start && state === s_start) { state := s_bdev_write_req }
    when (state === s_bdev_write_req && req.ready) {
      state := s_bdev_write_complete
    }
    when (state === s_bdev_write_complete && complete.valid) {
      state := s_bdev_read_req
    }
    when (state === s_bdev_read_req && req.ready) {
      state := s_bdev_read_complete
    }
    when (state === s_bdev_read_complete && complete.valid) {
      state := s_mem_read_req
    }

    when (tl.a.fire) { state := s_mem_read_resp }
    val (read_beat, read_sector_done) = Counter(tl.d.fire, dataBeats)
    val (read_sector, read_all_done) = Counter(read_sector_done, nSectors)
    when (read_sector_done) { state := s_mem_read_req }
    when (read_all_done) { state := s_done }

    req.valid := state.isOneOf(s_bdev_write_req, s_bdev_read_req)
    req.bits.addr := Mux(state === s_bdev_write_req, 0x10000.U, 0x0.U)
    req.bits.offset := 0.U
    req.bits.len := nSectors.U
    req.bits.write := state === s_bdev_write_req
    req.bits.tag := DontCare
    complete.ready := state.isOneOf(s_bdev_write_complete, s_bdev_read_complete)

    val dataSize = log2Ceil(dataBytes)
    tl.a.valid := state === s_mem_read_req
    tl.a.bits := edge.Get(0.U, read_sector << dataSize.U, dataSize.U)._2
    tl.d.ready := state === s_mem_read_resp

    tl.b.ready := false.B
    tl.c.valid := false.B
    tl.e.valid := false.B

    io.finished := state === s_done

    val beatBytes = dataBitsPerBeat / 8
    val full_beat = WireInit(UInt(8.W), init = Cat(read_sector, read_beat))
    val expected_data = Fill(beatBytes, full_beat)

    assert(!tl.d.valid || tl.d.bits.data === expected_data,
      "Unexpected data read\n")
  }
}

class BlockDeviceTrackerTest(implicit p: Parameters) extends LazyModule
    with HasBlockDeviceParameters {
  val bdParams = p(BlockDeviceKey).get
  val nSectors = 4
  val beatBytes = dataBitsPerBeat / 8

  val testBytes = Seq.tabulate(nSectors * dataBeats)(
    i => Seq.fill(beatBytes) { i.toByte }).flatten

  val testram = LazyModule(new TLTestRAM(
    address = AddressSet(0x0, 0xffff),
    beatBytes = beatBytes))
  val testrom = LazyModule(new TLROM(
    0x10000, 64 * dataBytes, testBytes,
    beatBytes = beatBytes))

  val tracker = LazyModule(new BlockDeviceTracker(0))
  val driver = LazyModule(new BlockDeviceTrackerTestDriver(nSectors))
  val xbar = LazyModule(new TLXbar)

  xbar.node := driver.node
  xbar.node := tracker.node
  testram.node := TLBuffer() := TLFragmenter(beatBytes, dataBytes) := xbar.node
  testrom.node := TLBuffer() := TLFragmenter(beatBytes, dataBytes) := xbar.node

  lazy val module = new LazyModuleImp(this) with HasUnitTestIO {
    val io = IO(new Bundle with UnitTestIO)
    val blkdev = Module(new BlockDeviceModel(nSectors, bdParams))
    blkdev.io <> tracker.module.io.bdev
    tracker.module.io.front <> driver.module.io.front
    driver.module.io.start := io.start
    io.finished := driver.module.io.finished
  }
}

class BlockDeviceTrackerTestWrapper(implicit p: Parameters) extends UnitTest {
  val testParams = p.alterPartial({
    case BlockDeviceKey => Some(BlockDeviceConfig())
  })
  val test = Module(LazyModule(
    new BlockDeviceTrackerTest()(testParams)).module)
  test.io.start := io.start
  io.finished := test.io.finished
}

class SerdesTest(implicit p: Parameters) extends LazyModule {
  val idBits = 2
  val beatBytes = 8
  val lineBytes = 64
  val serWidth = 32

  val fuzzer = LazyModule(new TLFuzzer(
    nOperations = 32,
    inFlight = 1 << idBits))

  val serdes = LazyModule(new TLSerdesser(
    flitWidth = serWidth,
    clientPortParams = None,
    managerPortParams = Some(TLSlavePortParameters.v1(
      beatBytes = beatBytes,
      managers = Seq(TLSlaveParameters.v1(
        address = Seq(AddressSet(0, 0xffff)),
        regionType = RegionType.UNCACHED,
        supportsGet = TransferSizes(1, lineBytes),
        supportsPutFull = TransferSizes(1, lineBytes)))
    ))
  ))

  val desser = LazyModule(new TLSerdesser(
    flitWidth = serWidth,
    managerPortParams = None,
    clientPortParams = Some(TLMasterPortParameters.v1(
      clients = Seq(TLMasterParameters.v1(
        name = "tl-desser",
        sourceId = IdRange(0, 1 << idBits)))
    ))
  ))

  val testram = LazyModule(new TLTestRAM(
    address = AddressSet(0, 0xffff),
    beatBytes = beatBytes))

  serdes.managerNode.get := TLBuffer() := fuzzer.node
  testram.node := TLBuffer() := TLFragmenter(beatBytes, lineBytes) := desser.clientNode.get

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) {
    val io = IO(new Bundle { val finished = Output(Bool()) })

    val qDepth = 5

    for (i <- 0 until 5) {
      desser.module.io.ser(i).in <> Queue(serdes.module.io.ser(i).out, qDepth)
      serdes.module.io.ser(i).in <> Queue(desser.module.io.ser(i).out, qDepth)
    }
    io.finished := fuzzer.module.io.finished
  }
}

class SerdesTestWrapper(implicit p: Parameters) extends UnitTest {
  val testReset = RegInit(true.B)
  val test = Module(LazyModule(new SerdesTest).module)
  io.finished := test.io.finished
  test.reset := testReset || reset.asBool

  when (testReset && io.start) { testReset := false.B }
}

class BidirectionalSerdesTest(phyParams: SerialPhyParams)(implicit p: Parameters) extends LazyModule {
  val idBits = 2
  val beatBytes = 8
  val lineBytes = 64

  val fuzzer = Seq.fill(2) { LazyModule(new TLFuzzer(
    nOperations = 32,
    inFlight = 1 << idBits)) }

  val serdes = Seq.fill(2) { LazyModule(new TLSerdesser(
    flitWidth = phyParams.flitWidth,
    clientPortParams = Some(TLMasterPortParameters.v1(
      clients = Seq(TLMasterParameters.v1(
        name = "tl-desser",
        sourceId = IdRange(0, 1 << idBits)))
    )),
    managerPortParams = Some(TLSlavePortParameters.v1(
      managers = Seq(TLSlaveParameters.v1(
        address = Seq(AddressSet(0, 0xffff)),
        regionType = RegionType.UNCACHED,
        supportsGet = TransferSizes(1, lineBytes),
        supportsPutFull = TransferSizes(1, lineBytes))
      ),
      beatBytes = 8
    ))
  )) }

  val testram = Seq.fill(2) { LazyModule(new TLTestRAM(
    address = AddressSet(0, 0xffff),
    beatBytes = beatBytes))
  }

  serdes(0).managerNode.get := TLBuffer() := fuzzer(0).node
  serdes(1).managerNode.get := TLBuffer() := fuzzer(1).node
  testram(0).node := TLBuffer() := TLFragmenter(beatBytes, lineBytes) := serdes(0).clientNode.get
  testram(1).node := TLBuffer() := TLFragmenter(beatBytes, lineBytes) := serdes(1).clientNode.get

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) {
    val io = IO(new Bundle { val finished = Output(Bool()) })

    phyParams match {
      case params: DecoupledInternalSyncSerialPhyParams => {
        val phys = Seq.fill(2) {
          val phy = Module(new DecoupledSerialPhy(5, params))
          phy.io.outer_clock := clock
          phy.io.inner_clock := clock
          phy.io.outer_reset := reset
          phy.io.inner_reset := reset
          phy
        }
        phys(0).io.inner_ser <> serdes(0).module.io.ser
        phys(1).io.inner_ser <> serdes(1).module.io.ser
        phys(0).io.outer_ser.in <> phys(1).io.outer_ser.out
        phys(1).io.outer_ser.in <> phys(0).io.outer_ser.out
      }
      case params: DecoupledExternalSyncSerialPhyParams => {
        val phys = Seq.fill(2) {
          val phy = Module(new DecoupledSerialPhy(5, params))
          phy.io.outer_clock := clock
          phy.io.inner_clock := clock
          phy.io.outer_reset := reset
          phy.io.inner_reset := reset
          phy
        }
        phys(0).io.inner_ser <> serdes(0).module.io.ser
        phys(1).io.inner_ser <> serdes(1).module.io.ser
        phys(0).io.outer_ser.in <> phys(1).io.outer_ser.out
        phys(1).io.outer_ser.in <> phys(0).io.outer_ser.out
      }
      case params: CreditedSourceSyncSerialPhyParams => {
        val phys = Seq.fill(2) {
          val phy = Module(new CreditedSerialPhy(5, params))
          phy.io.outgoing_clock := clock
          phy.io.incoming_clock := clock
          phy.io.inner_clock := clock
          phy.io.outgoing_reset := reset
          phy.io.incoming_reset := reset
          phy.io.inner_reset := reset
          phy
        }
        phys(0).io.inner_ser <> serdes(0).module.io.ser
        phys(1).io.inner_ser <> serdes(1).module.io.ser
        phys(0).io.outer_ser.in <> phys(1).io.outer_ser.out
        phys(1).io.outer_ser.in <> phys(0).io.outer_ser.out
      }
    }
    io.finished := fuzzer.map(_.module.io.finished).andR
  }
}

class BidirectionalSerdesTestWrapper(phyParams: SerialPhyParams, timeout: Int = 4096)(implicit p: Parameters) extends UnitTest(timeout) {
  val testReset = RegInit(true.B)
  val test = Module(LazyModule(new BidirectionalSerdesTest(phyParams)).module)
  io.finished := test.io.finished
  test.reset := testReset || reset.asBool

  when (testReset && io.start) { testReset := false.B }
}

// A module which generates random data and address values over TileLink
// CTC cannot transmit sub-word operations, so we limit ourselves to size >= 32b
class TLCTCTester(nOperations: Int = 32)(implicit p: Parameters) extends LazyModule {
  val node = TLClientNode(Seq(TLMasterPortParameters.v1(Seq(TLClientParameters(
    name = s"ctc-tester", sourceId = IdRange(0, 1))))))
  
  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) {
    val io = IO(new Bundle {
      val done = Output(Bool())
    })

    val (out, edge) = node.out(0)
    val (a_first, a_last, req_done) = edge.firstlast(out.a)
    val (d_first, d_last, resp_done) = edge.firstlast(out.d)

    val dataBits = edge.bundle.dataBits
    val addrBits = log2Up(edge.manager.maxAddress)

    val rand = new Random()
    val data_vec = VecInit(Seq.fill(nOperations)(rand.nextInt(1 << dataBits).U(dataBits.W)))
    val raw_addr_vec = VecInit(Seq.fill(nOperations)(rand.nextInt(1 << addrBits).U(addrBits.W)))
    val rw_vec = VecInit(Seq.fill(nOperations)(rand.nextBoolean().B)) // Is the access a read or a write
    val size_vec = VecInit(Seq.fill(nOperations)(if (rand.nextBoolean()) 4.U else 5.U)) // words and doublewords only

    val reqs_remaining = RegInit(nOperations.U)
    val resps_remaining = RegInit(nOperations.U)

    val idx = 32.U - reqs_remaining
    val currSize = size_vec(idx)
    val currAddr = (raw_addr_vec(idx) >> currSize) << currSize  

    val tlRead = edge.Get(fromSource = 0.U, toAddress = currAddr, lgSize = currSize)._2
    val tlWrite = edge.Put(fromSource = 0.U, toAddress = currAddr, lgSize = currSize, data = data_vec(idx))._2

    val (send_req :: wait_resp :: done :: Nil) = Enum(3)
    val state = RegInit(send_req)
    val inflight = RegInit(false.B)

    out.a.valid := !reset.asBool && reqs_remaining =/= 0.U && (!a_first || !inflight)
    out.b.ready := false.B
    out.c.valid := false.B
    out.d.ready := true.B 
    out.e.valid := false.B

    out.a.bits := Mux(rw_vec(idx), tlRead, tlWrite)

    when (out.a.fire) { 
      inflight := true.B 
    }.elsewhen (d_first && out.d.fire) { 
      inflight := false.B 
    }

    when (out.a.fire && a_last) {
      reqs_remaining := reqs_remaining - 1.U
    }
    when (out.d.fire && d_last) {
      resps_remaining := resps_remaining - 1.U
    }

    io.done := resps_remaining === 0.U
  }
}

class TLCTCTest(phyParams: SerialPhyParams)(implicit p: Parameters) extends LazyModule {
  val numChannels = 2
  val beatBytes = 8

  val testers = Seq.fill(2) { LazyModule(new TLCTCTester(nOperations = 32)) }

  val tl2ctc = Seq.fill(2) { LazyModule(new TileLinkToCTC(beatBytes = beatBytes)) }
  val ctc2tl = Seq.fill(2) { LazyModule(new CTCToTileLink(portId=0)) }

  val testrams = Seq.fill(2) { LazyModule(new TLTestRAM(
    address = AddressSet(0, 0xffff),
    beatBytes = beatBytes)) }
  
  tl2ctc(0).node := TLBuffer() := testers(0).node
  tl2ctc(1).node := TLBuffer() := testers(1).node

  testrams(0).node := TLBuffer() := ctc2tl(0).node
  testrams(1).node := TLBuffer() := ctc2tl(1).node

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) {
    val io = IO(new Bundle { val finished = Output(Bool()) })
    phyParams match {
      case params: CreditedSourceSyncSerialPhyParams => {
        val phys = Seq.fill(2) {
          val phy = Module(new CreditedSerialPhy(numChannels, params))
          phy.io.outgoing_clock := clock
          phy.io.incoming_clock := clock
          phy.io.inner_clock := clock
          phy.io.outgoing_reset := reset
          phy.io.incoming_reset := reset
          phy.io.inner_reset := reset
          phy
        }
        phys(0).io.inner_ser(0) <> tl2ctc(0).module.io.flit
        phys(0).io.inner_ser(1) <> ctc2tl(0).module.io.flit
        phys(1).io.inner_ser(0) <> ctc2tl(1).module.io.flit
        phys(1).io.inner_ser(1) <> tl2ctc(1).module.io.flit
        phys(0).io.outer_ser.in <> phys(1).io.outer_ser.out
        phys(1).io.outer_ser.in <> phys(0).io.outer_ser.out
      }
    }
    io.finished := testers.map(_.module.io.done).andR
  }
}

class TLCTCTestWrapper(phyParams: SerialPhyParams, timeout: Int = 4096)(implicit p: Parameters) extends UnitTest(timeout) {
  val testReset = RegInit(true.B)
  val test = Module(LazyModule(new TLCTCTest(phyParams)).module)
  io.finished := test.io.finished
  test.reset := testReset || reset.asBool
  when (testReset && io.start) { testReset := false.B }
}

class StreamWidthAdapterTest extends UnitTest {
  val smaller = Wire(new StreamIO(16))
  val larger = Wire(new StreamIO(64))

  val data = VecInit(
    0xab13.U, 0x71ff.U, 0x6421.U, 0x9123.U,
    0xbbdd.U, 0x1542.U, 0x8912.U)

  val keep = VecInit(
    "b11".U, "b10".U, "b11".U, "b00".U,
    "b11".U, "b01".U, "b11".U)

  val (inIdx, inDone)   = Counter(smaller.in.fire,  data.size)
  val (outIdx, outDone) = Counter(smaller.out.fire, data.size)

  val started = RegInit(false.B)
  val sending = RegInit(false.B)
  val receiving = RegInit(false.B)

  smaller.out.valid := sending
  smaller.out.bits.data := data(outIdx)
  smaller.out.bits.keep := keep(outIdx)
  smaller.out.bits.last := outIdx === (data.size - 1).U
  smaller.in.ready := receiving

  StreamWidthAdapter(larger, smaller)
  larger.in <> Queue(larger.out, 2)

  when (io.start && !started) {
    started := true.B
    sending := true.B
    receiving := true.B
  }

  when (outDone)  { sending   := false.B }
  when (inDone) { receiving := false.B }

  io.finished := !sending && !receiving

  assert(!smaller.in.valid ||
    (smaller.in.bits.data === data(inIdx) &&
     smaller.in.bits.keep === keep(inIdx) &&
     smaller.in.bits.last === inDone),
    "StreamWidthAdapterTest: Data, keep, or last does not match")
}

class SwitcherDummy(implicit p: Parameters) extends LazyModule {
  val node = TLClientNode(Seq(TLMasterPortParameters.v1(Seq(TLClientParameters(
    "dummy", IdRange(0, 1))))))

  lazy val module = new LazyModuleImp(this) {
    val (tl, edge) = node.out(0)

    tl.a.valid := false.B
    tl.a.bits  := DontCare
    tl.b.ready := false.B
    tl.c.valid := false.B
    tl.c.bits  := DontCare
    tl.d.ready := false.B
    tl.e.valid := false.B
    tl.e.bits  := DontCare
  }
}

class SwitcherTest(implicit p: Parameters) extends LazyModule {
  val inIdBits = 3
  val beatBytes = 8
  val lineBytes = 64
  val inChannels = 4
  val outChannels = 2
  val outIdBits = inIdBits + log2Ceil(inChannels)
  val address = Seq(AddressSet(0x0, 0xffff))

  val fuzzers = Seq.fill(outChannels) {
    LazyModule(new TLFuzzer(
      nOperations = 32,
      inFlight = 1 << inIdBits))
  }

  val dummies = Seq.fill(outChannels) {
    Seq.fill(inChannels/outChannels-1) {
      LazyModule(new SwitcherDummy)
    }
  }

  val switcher = LazyModule(new TLSwitcher(
    inChannels, Seq(1, outChannels), Seq.fill(inChannels)(address),
    beatBytes = beatBytes, lineBytes = lineBytes, idBits = outIdBits))

  val error = LazyModule(new TLError(
    DevNullParams(address, beatBytes, lineBytes), beatBytes = beatBytes))

  val rams = Seq.fill(outChannels) {
    LazyModule(new TLTestRAM(
      address = address.head,
      beatBytes = beatBytes))
  }

  fuzzers.zip(dummies).foreach { case (fuzzer, dummy) =>
    dummy.foreach(switcher.innode := _.node)
    switcher.innode := fuzzer.node
  }

  error.node := switcher.outnodes(0)
  rams.foreach(
    _.node :=
    TLBuffer() :=
    TLFragmenter(beatBytes, lineBytes) :=
    switcher.outnodes(1))

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) {
    val io = IO(new Bundle with UnitTestIO)

    io.finished := fuzzers.map(_.module.io.finished).reduce(_ && _)
    switcher.module.io.sel := 1.U
  }
}

class SwitchTestWrapper(implicit p: Parameters) extends UnitTest {
  val test = Module(LazyModule(new SwitcherTest).module)
  test.io.start := io.start
  io.finished := test.io.finished
}

class TLRingNetworkTest(implicit p: Parameters) extends LazyModule {
  val beatBytes = 8
  val blockBytes = p(CacheBlockBytes)

  val fuzzers = Seq.tabulate(2) { i =>
    LazyModule(new TLFuzzer(
      nOperations = 64,
      overrideAddress = Some(AddressSet(i * 0x2000, 0x1fff))))
  }
  val rams = Seq.tabulate(4) { i =>
    LazyModule(new TLTestRAM(
      address = AddressSet(i * 0x1000, 0xfff),
      beatBytes = 8))
  }
  val ring = LazyModule(new TLRingNetwork(
    inputMap = Some(Seq(1, 0)),
    outputMap = Some(Seq(0, 2, 1, 3))))

  fuzzers.foreach(ring.node := _.node)
  rams.foreach(_.node := TLFragmenter(beatBytes, blockBytes) := ring.node)

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) {
    val io = IO(new Bundle with UnitTestIO)

    io.finished := fuzzers.map(_.module.io.finished).reduce(_ && _)
  }
}

class TLRingNetworkTestWrapper(implicit p: Parameters) extends UnitTest {
  val test = Module(LazyModule(new TLRingNetworkTest).module)
  test.io.start := io.start
  io.finished := test.io.finished
}

class NetworkXbarTestDriver(nOut: Int, streams: Seq[(Int, Seq[Int])]) extends Module {
  val bundleType = new NetworkBundle(nOut, UInt(32.W))
  val io = IO(new Bundle with UnitTestIO {
    val out = Decoupled(bundleType)
  })

  val maxLength = streams.map(_._2.length).reduce(max(_, _))
  val streamIdx = RegInit(0.U(log2Ceil(maxLength).W))
  val (curStream, streamDone) = Counter(io.out.fire && io.out.bits.last, streams.length)

  when (io.out.fire) {
    streamIdx := Mux(io.out.bits.last, 0.U, streamIdx + 1.U)
  }

  val outs = VecInit(streams.map { case (outId, streamInit) =>
    val streamData = VecInit(streamInit.map(_.U(32.W)))
    val netData = Wire(bundleType)
    netData.netId := outId.U
    netData.payload := streamData(streamIdx)
    netData.last := streamIdx === (streamInit.length-1).U
    netData
  })

  val (s_start :: s_send :: s_done :: Nil) = Enum(3)
  val state = RegInit(s_start)

  when (state === s_start && io.start) { state := s_send }
  when (streamDone) { state := s_done }

  io.out.valid := state === s_send
  io.out.bits := outs(curStream)
  io.finished := state === s_done
}

class NetworkXbarTestChecker(nOut: Int, id: Int, streams: Seq[Seq[Int]]) extends Module {
  val bundleType = new NetworkBundle(nOut, UInt(32.W))
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(bundleType))
    val finished = Output(Bool())
  })

  val maxLength = streams.map(_.length).reduce(max(_, _))
  val streamIdx = RegInit(0.U(log2Ceil(maxLength).W))
  val (curStream, streamDone) = Counter(io.in.fire && io.in.bits.last, streams.length)

  when (io.in.fire) {
    streamIdx := Mux(io.in.bits.last, 0.U, streamIdx + 1.U)
  }

  streams.zipWithIndex.foreach { case (streamInit, i) =>
    val streamExpect = VecInit(streamInit.map(_.U(32.W)))
    val streamLast = streamIdx === (streamInit.length-1).U

    when (curStream === i.U && io.in.valid) {
      assert(io.in.bits.payload === streamExpect(streamIdx), s"Unexpected data at output ${id}")
      assert(io.in.bits.last === streamLast, s"Unexpect last at output ${id}")
    }
  }

  assert(!io.in.valid || io.in.bits.netId === id.U, s"Output ${id} got data intended for another")

  val finished = RegInit(false.B)

  when (streamDone) { finished := true.B }

  io.in.ready := !finished
  io.finished := finished
}

class NetworkXbarTest extends UnitTest {
  val nIn = 2
  val nOut = 2
  val driverStreams = Seq(
    Seq((1, Seq(0x43, 0x21, 0x55, 0x34)),
        (0, Seq(0x11, 0x53, 0x20))),
    Seq((0, Seq(0xa2, 0xb7, 0x4d, 0x18, 0xce)),
        (1, Seq(0x89, 0x9A))))
  val checkerStreams = Seq(
    Seq(driverStreams(1)(0)._2, driverStreams(0)(1)._2),
    Seq(driverStreams(0)(0)._2, driverStreams(1)(1)._2))

  val drivers = driverStreams.map(
    streams => Module(new NetworkXbarTestDriver(nOut, streams)))

  val checkers = Seq.tabulate(nOut) { id =>
    val streams = checkerStreams(id)
    Module(new NetworkXbarTestChecker(nOut, id, streams))
  }

  val xbar = Module(new NetworkXbar(nIn, nOut, UInt(32.W)))
  xbar.io.in <> drivers.map(_.io.out)
  checkers.zip(xbar.io.out).foreach { case (checker, out) =>
    checker.io.in <> out
  }

  val finished = drivers.map(_.io.finished) ++ checkers.map(_.io.finished)

  drivers.foreach(_.io.start := io.start)
  io.finished := finished.reduce(_ && _)
}

case class TLRequestDescriptor(
  address: BigInt,
  isWrite: Boolean,
  data: BigInt = 0,
  size: Int = 3 // log2(8) = 3 => 8 bytes by default
)

class OffchipRouterTestDriver(reqs: Seq[TLRequestDescriptor])(implicit p: Parameters) extends LazyModule {
  val node = TLClientNode(Seq(TLMasterPortParameters.v1(Seq(TLClientParameters(
    name = "offchip_router_test_driver", sourceId = IdRange(0, 1))))))

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) {
    val io = IO(new Bundle {
      val start = Input(Bool())
      val finished = Output(Bool())
    })

    val (tl, edge) = node.out(0)
    val nReqs = reqs.size

    val reqIdx = RegInit(0.U(log2Ceil(nReqs + 1).W))

    val addresses = VecInit(reqs.map(r => r.address.U(edge.bundle.addressBits.W)))
    val writes    = VecInit(reqs.map(r => r.isWrite.B))
    val datas     = VecInit(reqs.map(r => r.data.U(edge.bundle.dataBits.W)))
    val sizes     = VecInit(reqs.map(r => r.size.U(edge.bundle.sizeBits.W)))

    val (s_idle :: s_req :: s_resp :: s_done :: Nil) = Enum(4)
    val state = RegInit(s_idle)

    when (state === s_idle && io.start) { state := s_req }

    // A channel: send requests
    val currAddr  = addresses(reqIdx)
    val currWrite = writes(reqIdx)
    val currData  = datas(reqIdx)
    val currSize  = sizes(reqIdx)

    val putBits = edge.Put(0.U, currAddr, currSize, currData)._2
    val getBits = edge.Get(0.U, currAddr, currSize)._2

    tl.a.valid := state === s_req
    tl.a.bits  := Mux(currWrite, putBits, getBits)

    // D channel: accept responses
    tl.d.ready := state === s_resp

    when (tl.a.fire) { state := s_resp }
    when (tl.d.fire) {
      reqIdx := reqIdx + 1.U
      when (reqIdx === (nReqs - 1).U) {
        state := s_done
      }.otherwise {
        state := s_req
      }
    }

    tl.b.ready := false.B
    tl.c.valid := false.B
    tl.c.bits  := DontCare
    tl.e.valid := false.B
    tl.e.bits  := DontCare

    io.finished := state === s_done
  }
}

class OffchipRouterTestChecker(portId: Int, expectedReqs: Seq[TLRequestDescriptor])(implicit p: Parameters) extends LazyModule {
  val node = TLManagerNode(Seq(TLSlavePortParameters.v1(
    managers = Seq(TLSlaveParameters.v1(
      address = p(OffchipAddressRange),
      supportsGet = TransferSizes(1, 64),
      supportsPutFull = TransferSizes(1, 64))),
    beatBytes = 8
  )))

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) {
    val io = IO(new Bundle {
      val finished = Output(Bool())
    })

    val (tl, edge) = node.in(0)
    val nExpected = expectedReqs.size

    if (nExpected == 0) {
      // No requests expected on this port — just tie off and assert nothing arrives
      tl.a.ready := false.B
      tl.d.valid := false.B
      tl.d.bits  := DontCare
      tl.b.valid := false.B
      tl.b.bits  := DontCare
      tl.c.ready := false.B
      tl.e.ready := false.B
      assert(!tl.a.valid, s"Checker $portId: unexpected request on port with no expected traffic")
      io.finished := true.B
    } else {
      val reqIdx = RegInit(0.U(log2Ceil(nExpected + 1).W))

      val expAddrs   = VecInit(expectedReqs.map(r => r.address.U(edge.bundle.addressBits.W)))
      val expWrites  = VecInit(expectedReqs.map(r => r.isWrite.B))
      val expDatas   = VecInit(expectedReqs.map(r => r.data.U(edge.bundle.dataBits.W)))
      val expSizes   = VecInit(expectedReqs.map(r => r.size.U(edge.bundle.sizeBits.W)))

      val (s_wait_req :: s_send_resp :: s_done :: Nil) = Enum(3)
      val state = RegInit(s_wait_req)

      // Capture request info for response
      val savedOpcode = Reg(chiselTypeOf(tl.a.bits.opcode))
      val savedSize   = Reg(chiselTypeOf(tl.a.bits.size))
      val savedSource = Reg(chiselTypeOf(tl.a.bits.source))

      // A channel: accept and check requests
      tl.a.ready := state === s_wait_req

      when (tl.a.fire) {
        // Check address
        assert(tl.a.bits.address === expAddrs(reqIdx),
          s"Checker $portId: address mismatch")
        // Check opcode (PutFullData = 0, Get = 4)
        when (expWrites(reqIdx)) {
          assert(tl.a.bits.opcode === TLMessages.PutFullData,
            s"Checker $portId: expected Put")
          assert(tl.a.bits.data === expDatas(reqIdx),
            s"Checker $portId: write data mismatch")
        }.otherwise {
          assert(tl.a.bits.opcode === TLMessages.Get,
            s"Checker $portId: expected Get")
        }
        // Check size
        assert(tl.a.bits.size === expSizes(reqIdx),
          s"Checker $portId: size mismatch")

        savedOpcode := tl.a.bits.opcode
        savedSize   := tl.a.bits.size
        savedSource := tl.a.bits.source
        state := s_send_resp
      }

      // D channel: send response
      tl.d.valid := state === s_send_resp
      tl.d.bits  := edge.AccessAck(savedSource, savedSize)
      // Override for Get responses (need AccessAckData)
      when (savedOpcode === TLMessages.Get) {
        tl.d.bits := edge.AccessAck(savedSource, savedSize, 0.U)
      }

      when (tl.d.fire) {
        reqIdx := reqIdx + 1.U
        when (reqIdx === (nExpected - 1).U) {
          state := s_done
        }.otherwise {
          state := s_wait_req
        }
      }

      tl.b.valid := false.B
      tl.b.bits  := DontCare
      tl.c.ready := false.B
      tl.e.ready := false.B

      io.finished := state === s_done
    }
  }
}

class OffchipRouterTest(val nChips: Int, val nPorts: Int, val reqsPerChip: Int = 4)(implicit p: Parameters) extends LazyModule {

  require(Integer.bitCount(nChips) == 1, "nChips must be a power of 2")
  require(nPorts > 0, "must have at least one port")

  val params = new ChipletRoutingParams(
    routerParams = OffchipRouterParams(tableAddress = 0x1000L, tableEntries = nChips),
    ports = Nil
  )
  val beatBytes = 8
  val tableBase = params.routerParams.tableAddress
  val tableEntries = params.routerParams.tableEntries
  val regsPerEntry = 4

  val router = LazyModule(new OffchipRouter(params, beatBytes = beatBytes))

  // Build MMIO request sequence: program chip ID, then program routing table
  val rand = new Random()
  val chipId = rand.nextInt(nChips) + 1 // this chip's ID (1 to nChips)
  // All other chip IDs (1 to nChips, excluding this chip), each mapped to a random port
  val otherChipIds = (1 to nChips).filter(_ != chipId)
  val tableData = otherChipIds.map { cid => (cid, rand.nextInt(nPorts)) } // (chipID, port)

  val mmioReqs: Seq[TLRequestDescriptor] = {
    // Each regmap field is beat-aligned (offset * beatBytes), so full-word writes work

    // Program chip ID register
    val chipIdAddr = tableBase + (tableEntries * regsPerEntry) * beatBytes
    val progChipId = Seq(TLRequestDescriptor(chipIdAddr, isWrite = true, data = chipId))

    // Program routing table entries (valid, chipID, port for each remote chip)
    val progTable = tableData.zipWithIndex.flatMap { case ((cid, port), idx) =>
      val baseAddr = tableBase + (idx * regsPerEntry) * beatBytes
      Seq(
        TLRequestDescriptor(baseAddr + 0 * beatBytes, isWrite = true, data = 1),       // valid
        TLRequestDescriptor(baseAddr + 1 * beatBytes, isWrite = true, data = cid),      // chipID
        TLRequestDescriptor(baseAddr + 2 * beatBytes, isWrite = true, data = port),     // port
      )
    }

    progChipId ++ progTable
  }

  // Build data request sequence: reqsPerChip random accesses to each remote chip, shuffled
  val dataReqs: Seq[TLRequestDescriptor] = {
    val offset = p(OffchipAddressRange).map(_.base).min
    val offsetBits = log2Ceil(offset)
    val reqs = otherChipIds.flatMap { cid =>
      Seq.fill(reqsPerChip) {
        val baseAddr = BigInt(cid) << offsetBits
        val addr = baseAddr + (BigInt(offsetBits, rand) & ~BigInt(7)) // align to 8 bytes
        TLRequestDescriptor(addr, isWrite = rand.nextBoolean(), data = BigInt(64, rand))
      }
    }
    rand.shuffle(reqs)
  }

  // Build chipID -> port lookup from tableData
  val chipIdToPort: Map[Int, Int] = tableData.map { case (cid, port) => cid -> port }.toMap

  // Determine expected port for each dataReq based on its address tag
  val offset = p(OffchipAddressRange).map(_.base).min
  val offsetBits = log2Ceil(offset)

  def reqPort(r: TLRequestDescriptor): Int = {
    val addrChipId = (r.address >> offsetBits).toInt
    chipIdToPort(addrChipId)
  }

  // Partition dataReqs by port, preserving order within each port
  val reqsByPort: Seq[Seq[TLRequestDescriptor]] = Seq.tabulate(nPorts) { port =>
    dataReqs.filter(r => reqPort(r) == port)
  }

  val mmio_driver = LazyModule(new OffchipRouterTestDriver(mmioReqs))
  val driver = LazyModule(new OffchipRouterTestDriver(dataReqs))

  val checkers = Seq.tabulate(nPorts) { id =>
    LazyModule(new OffchipRouterTestChecker(id, reqsByPort(id)))
  }

  router.node := TLBuffer() := driver.node
  router.routing_table_node := TLBuffer() := mmio_driver.node
  checkers.foreach(_.node := TLBuffer() := router.node)

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) {
    val io = IO(new Bundle {
      val finished = Output(Bool())
    })

    // Phase 1: MMIO driver programs chip ID + routing table
    val mmioFinished = mmio_driver.module.io.finished
    mmio_driver.module.io.start := true.B

    // Verify chip ID was programmed correctly
    when (mmioFinished) {
      assert(router.module.io.chip_id(0) === chipId.U, "Chip ID mismatch after programming")
    }

    // Phase 2: Data driver sends requests through the router
    driver.module.io.start := mmioFinished
    io.finished := driver.module.io.finished
    
  }
}

class OffchipRouterTestWrapper(nChips: Int, nPorts: Int, reqsPerChip: Int = 4, timeout: Int = 8192)(implicit p: Parameters) extends UnitTest(timeout) {
  val test = Module(LazyModule(new OffchipRouterTest(nChips, nPorts, reqsPerChip)).module)
  io.finished := test.io.finished
}

class SPITSITest(maxBytes: Int)(implicit p: Parameters) extends LazyModule {
  val tsi2tl = LazyModule(new TSIToTileLink)
  val testram = LazyModule(new TLTestRAM(
    address = AddressSet(0x8000, 0x7fff),
    beatBytes = 8))

  // The memory is slower than SPI, so requests and replies have to be buffered
  testram.node := TLBuffer() := TLDelayer(0.99) := tsi2tl.node

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) {
    val io = IO(new SPITSIIO)
    val spi_to_serial = Module(new SPIToSerial(nEntries = 64, maxBytes))
    val width_adapter = Module(new SerialWidthAdapter(8, TSI.WIDTH))
    tsi2tl.module.io.tsi.flipConnect(width_adapter.io.wide)
    width_adapter.io.narrow.flipConnect(spi_to_serial.io.serial)
    io.spi <> spi_to_serial.io.spi
    io.dropped := spi_to_serial.io.dropped
    io.tsi2tl_state := tsi2tl.module.io.state
  }
}

class SPITSITestWrapper(timeout: Int = 1000000)(implicit p: Parameters) extends UnitTest(timeout) {
  val maxBytes = 256
  val test = Module(LazyModule(new SPITSITest(maxBytes)).module)

  // The first byte is in the low bits. CSn rises after `bytes` bytes of the reply, or of the frame if there is
  // no reply. The port then has to show `dropped`, and `reset` resets it before the next frame.
  case class Frame(request: BigInt, reply: BigInt, bytes: BigInt, dropped: Boolean = false, reset: Boolean = false)
  def read(addr: BigInt, words: BigInt, data: BigInt = 0) =
    Frame(((words - 1) << 96) | (addr << 32), (data << 8) | 0x88, 1 + 4 * words)
  def write(addr: BigInt, words: BigInt, data: BigInt) =
    Frame((data << 160) | ((words - 1) << 96) | (addr << 32) | 1, 0x88, 1)
  def silent(frame: Frame, bytes: Int = 2 * maxBytes) = frame.copy(reply = 0, bytes = bytes, dropped = true)

  val rand = new Random(0)
  val word = BigInt(32, rand)
  val block = BigInt(8 * maxBytes, rand)
  val max = maxBytes / 4
  val readWord = read(0xa004, 1, word)
  val readBlock = read(0xc004, max, block)
  val good = Seq(write(0xa004, 1, word), write(0xc004, max, block), readWord, readBlock,
    readWord.copy(bytes = 4)) // a cut in the last byte of a reply does no harm
  val bad = Seq(
    // CSn cuts these off in the header, in the data, where the memory ends, and in the reply
    silent(write(0x4, 1, word), 8),
    silent(write(0xffec, max, block), 40),
    readWord.copy(bytes = 3, dropped = true),
    readBlock.copy(bytes = 2, dropped = true),
    // These are too long. No memory is at 0x4, so the TileLink monitor stops the test if one gets there.
    silent(write(0x4, max + 1, block)),
    silent(write(0x4, 2 * max, block)),
    silent(read(0x4, max + 1)),
    silent(read(0x4, (BigInt(1) << 32) + 1)))
  // After a bad frame the port ignores a write until it is reset
  val frames = good ++ bad.flatMap(Seq(_, silent(write(0xc004, max, 0), 128).copy(reset = true), readBlock))

  val s_idle :: s_frame :: s_gap :: s_done :: Nil = Enum(4)
  val state = RegInit(s_idle)
  val index = RegInit(0.U(log2Ceil(frames.size).W))
  val request = VecInit(frames.map(_.request.U))(index)
  val reply = VecInit(frames.map(_.reply.U))(index)
  val bytes = VecInit(frames.map(_.bytes.U))(index)
  val dropped = VecInit(frames.map(_.dropped.B))(index)
  val resets = VecInit(frames.map(_.reset.B))(index)

  val sck = RegInit(false.B)
  val (bit, byteDone) = Counter(sck, 8)
  val sent = RegInit(0.U(16.W))
  val received = RegInit(0.U(16.W))
  val rx = Reg(UInt(8.W))
  test.io.spi.csn := RegNext(state =/= s_frame, true.B)
  test.io.spi.sck := sck
  test.io.spi.mosi := (request >> Cat(sent, 7.U - bit))(0)
  when (state === s_frame && !test.io.spi.csn) {
    sck := !sck
    when (!sck) { rx := Cat(rx, test.io.spi.miso) }
    assert(!sck || test.io.spi.miso === rx(0), "SPITSITest: MISO changed while SCK is high")
  }
  when (byteDone) {
    val replying = received =/= 0.U || rx =/= 0.U
    assert(!replying || (reply =/= 0.U && rx === (reply >> (received << 3))(7, 0)), "SPITSITest: Wrong reply")
    sent := sent + 1.U
    received := received + replying
    when (Mux(reply === 0.U, sent + 1.U, received + replying) === bytes) { state := s_gap }
  }

  // CSn is high for the 12 clocks that the README asks for, between frames and after a reset
  when (state === s_idle && ShiftRegister(io.start, 12, false.B, true.B)) { state := s_frame }
  val timer = RegInit(0.U(5.W))
  test.reset := reset.asBool || (resets && timer > 11.U && timer < 17.U)
  when (state === s_gap) {
    timer := timer + 1.U
    when (timer === 11.U) { assert(test.io.dropped === dropped, "SPITSITest: Wrong dropped") }
    when (timer === Mux(resets, 27.U, 11.U)) {
      timer := 0.U
      sent := 0.U
      received := 0.U
      index := index + 1.U
      state := Mux(index === (frames.size - 1).U, s_done, s_frame)
    }
  }
  io.finished := state === s_done
}

object TestChipUnitTests {
  def apply(implicit p: Parameters): Seq[UnitTest] =
    Seq(
      Module(new BlockDeviceTrackerTestWrapper),
      Module(new SerdesTestWrapper),
      Module(new BidirectionalSerdesTestWrapper(DecoupledInternalSyncSerialPhyParams(), 5000)),
      Module(new BidirectionalSerdesTestWrapper(CreditedSourceSyncSerialPhyParams(), 10000)),
      Module(new SwitchTestWrapper),
      Module(new StreamWidthAdapterTest),
      Module(new NetworkXbarTest),
      Module(new TLRingNetworkTestWrapper),
      Module(new TLCTCTestWrapper(CreditedSourceSyncSerialPhyParams(flitWidth = 32, phitWidth = 4), 20000)),
      Module(new OffchipRouterTestWrapper(nChips = 4, nPorts = 2)),
      Module(new OffchipRouterTestWrapper(nChips = 8, nPorts = 3, reqsPerChip = 8)),
      Module(new SPITSITestWrapper)
    )
}
