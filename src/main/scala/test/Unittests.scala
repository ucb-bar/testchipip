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
  size: Int = 3, // log2(8) = 3 => 8 bytes by default
  expectDenied: Boolean = false,
  expectData: Option[BigInt] = None // For reads: check the (single beat) response data
)

// Sends the requests in order. With nSources > 1, requests are issued without waiting for
// earlier responses (one in flight per source). Multi-beat Puts/Gets are supported.
class OffchipRouterTestDriver(reqs: Seq[TLRequestDescriptor], nSources: Int = 1)(implicit p: Parameters) extends LazyModule {
  require(isPow2(nSources))
  val node = TLClientNode(Seq(TLMasterPortParameters.v1(Seq(TLClientParameters(
    name = "offchip_router_test_driver", sourceId = IdRange(0, nSources))))))

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) {
    val io = IO(new Bundle {
      val start = Input(Bool())
      val finished = Output(Bool())
    })

    val (tl, edge) = node.out(0)
    val nReqs = reqs.size

    val sendIdx = RegInit(0.U(log2Ceil(nReqs + 1).W))

    val addresses = VecInit(reqs.map(r => r.address.U(edge.bundle.addressBits.W)))
    val writes    = VecInit(reqs.map(r => r.isWrite.B))
    val datas     = VecInit(reqs.map(r => r.data.U(edge.bundle.dataBits.W)))
    val sizes     = VecInit(reqs.map(r => r.size.U(edge.bundle.sizeBits.W)))
    val denieds   = VecInit(reqs.map(r => r.expectDenied.B))
    val checks    = VecInit(reqs.map(r => r.expectData.isDefined.B))
    val expDatas  = VecInit(reqs.map(r => r.expectData.getOrElse(BigInt(0)).U(edge.bundle.dataBits.W)))

    val inflight   = RegInit(VecInit(Seq.fill(nSources)(false.B)))
    val infDenied  = Reg(Vec(nSources, Bool()))
    val infCheck   = Reg(Vec(nSources, Bool()))
    val infData    = Reg(Vec(nSources, UInt(edge.bundle.dataBits.W)))

    val src = if (nSources == 1) 0.U else sendIdx(log2Ceil(nSources) - 1, 0)

    val currAddr  = addresses(sendIdx)
    val currWrite = writes(sendIdx)
    val currData  = datas(sendIdx)
    val currSize  = sizes(sendIdx)

    val putBits = edge.Put(src, currAddr, currSize, currData)._2
    val getBits = edge.Get(src, currAddr, currSize)._2

    val (a_first, _, a_done, _) = edge.count(tl.a)
    val (_, d_last, _, _) = edge.count(tl.d)

    tl.a.valid := io.start && (sendIdx < nReqs.U) && (!inflight(src) || !a_first)
    tl.a.bits  := Mux(currWrite, putBits, getBits)

    when (tl.a.fire && a_first) {
      inflight(src)  := true.B
      infDenied(src) := denieds(sendIdx)
      infCheck(src)  := checks(sendIdx)
      infData(src)   := expDatas(sendIdx)
    }
    when (a_done) { sendIdx := sendIdx + 1.U }

    tl.d.ready := true.B
    when (tl.d.fire) {
      val s = tl.d.bits.source
      assert(inflight(s), "Driver: response for a source with nothing in flight")
      assert(tl.d.bits.denied === infDenied(s), "Driver: unexpected denied value in response")
      assert(!infCheck(s) || tl.d.bits.data === infData(s), "Driver: read data mismatch")
      when (d_last) { inflight(s) := false.B }
    }

    tl.b.ready := false.B
    tl.c.valid := false.B
    tl.c.bits  := DontCare
    tl.e.valid := false.B
    tl.e.bits  := DontCare

    io.finished := (sendIdx === nReqs.U) && !inflight.asUInt.orR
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

      val savedOpcode = Reg(chiselTypeOf(tl.a.bits.opcode))
      val savedSize   = Reg(chiselTypeOf(tl.a.bits.size))
      val savedSource = Reg(chiselTypeOf(tl.a.bits.source))

      val (a_first, a_last, _) = edge.firstlast(tl.a)
      val (_, d_last, _) = edge.firstlast(tl.d)

      // A channel: accept and check every beat of a request
      tl.a.ready := state === s_wait_req

      when (tl.a.fire) {
        assert(tl.a.bits.address === expAddrs(reqIdx), s"Checker $portId: address mismatch")
        assert(tl.a.bits.size === expSizes(reqIdx), s"Checker $portId: size mismatch")
        when (expWrites(reqIdx)) {
          assert(tl.a.bits.opcode === TLMessages.PutFullData, s"Checker $portId: expected Put")
          assert(tl.a.bits.data === expDatas(reqIdx), s"Checker $portId: write data mismatch")
        }.otherwise {
          assert(tl.a.bits.opcode === TLMessages.Get, s"Checker $portId: expected Get")
        }
        when (a_first) {
          savedOpcode := tl.a.bits.opcode
          savedSize   := tl.a.bits.size
          savedSource := tl.a.bits.source
        }
        when (a_last) { state := s_send_resp }
      }

      // D channel: AccessAck, or AccessAckData with one beat per beatBytes of the request
      tl.d.valid := state === s_send_resp
      tl.d.bits  := Mux(savedOpcode === TLMessages.Get,
        edge.AccessAck(savedSource, savedSize, 0.U),
        edge.AccessAck(savedSource, savedSize))

      when (tl.d.fire && d_last) {
        reqIdx := reqIdx + 1.U
        state := Mux(reqIdx === (nExpected - 1).U, s_done, s_wait_req)
      }

      tl.b.valid := false.B
      tl.b.bits  := DontCare
      tl.c.ready := false.B
      tl.e.ready := false.B

      assert(!(state === s_done && tl.a.valid), s"Checker $portId: request after all expected requests")

      io.finished := state === s_done
    }
  }
}

// Flow: (1) off-chip requests before the table is programmed must all be denied,
//       (2) program chip ID + routing table,
//       (3) a pipelined mix of legal requests and requests to unmapped chip IDs,
//       (4) check the illegal-request debug CSRs.
// With avoidPort0, nothing is routed to port 0, whose checker never raises a.ready and asserts
// that no request arrives: illegal requests must be denied without port 0's help.
class OffchipRouterTest(val nChips: Int, val nPorts: Int, val reqsPerChip: Int = 4, val avoidPort0: Boolean = false, val seed: Long = 0)(implicit p: Parameters) extends LazyModule {

  require(Integer.bitCount(nChips) == 1, "nChips must be a power of 2")
  require(nPorts > 0, "must have at least one port")
  require(!avoidPort0 || nPorts > 1)

  val params = new ChipletRoutingParams(
    routerParams = OffchipRouterParams(tableAddress = 0x1000L, tableEntries = nChips),
    ports = Nil
  )
  val beatBytes = 8
  val tableBase = params.routerParams.tableAddress
  val tableEntries = params.routerParams.tableEntries
  val regsPerEntry = 4

  val router = LazyModule(new OffchipRouter(params, beatBytes = beatBytes))

  val rand = new Random(seed) // fixed per test so a failure reproduces
  val chipId = rand.nextInt(nChips) + 1 // this chip's ID (1 to nChips)
  // All other chip IDs (1 to nChips, excluding this chip), each mapped to a random port
  val otherChipIds = (1 to nChips).filter(_ != chipId)
  def randPort = if (avoidPort0) 1 + rand.nextInt(nPorts - 1) else rand.nextInt(nPorts)
  val tableData = otherChipIds.map { cid => (cid, randPort) } // (chipID, port)
  // IDs with no table entry: this chip, and IDs beyond the programmed ones
  val unmappedChipIds = Seq(chipId) ++ ((nChips + 1) until (2 * nChips))

  val offset = p(OffchipAddressRange).map(_.base).min
  val offsetBits = log2Ceil(offset)
  def randAddr(cid: Int, align: Int = 8) =
    (BigInt(cid) << offsetBits) + (BigInt(offsetBits, rand) & ~BigInt(align - 1))

  val chipIdAddr = tableBase + (tableEntries * regsPerEntry) * beatBytes
  val debugBase  = chipIdAddr + (4 + nPorts) * beatBytes

  // Phase 1: requests before anything is programmed. Includes multi-beat (64 byte) Puts and Gets.
  val preReqs: Seq[TLRequestDescriptor] = (1 to nChips).flatMap { cid => Seq(
    TLRequestDescriptor(randAddr(cid), isWrite = true, data = BigInt(64, rand), expectDenied = true),
    TLRequestDescriptor(randAddr(cid), isWrite = false, expectDenied = true),
    TLRequestDescriptor(randAddr(cid, 64), isWrite = true, data = BigInt(64, rand), size = 6, expectDenied = true),
    TLRequestDescriptor(randAddr(cid, 64), isWrite = false, size = 6, expectDenied = true),
  )}

  // Phase 2: program chip ID, then the routing table
  val mmioReqs: Seq[TLRequestDescriptor] = {
    val progChipId = Seq(TLRequestDescriptor(chipIdAddr, isWrite = true, data = chipId))
    val progTable = tableData.zipWithIndex.flatMap { case ((cid, port), idx) =>
      val baseAddr = tableBase + (idx * regsPerEntry) * beatBytes
      Seq(
        // chipID and port first so a half-programmed entry is never valid
        TLRequestDescriptor(baseAddr + 1 * beatBytes, isWrite = true, data = cid),      // chipID
        TLRequestDescriptor(baseAddr + 2 * beatBytes, isWrite = true, data = port),     // port
        TLRequestDescriptor(baseAddr + 0 * beatBytes, isWrite = true, data = 1),        // valid
      )
    }
    progChipId ++ progTable
  }

  // Phase 3: legal requests to every remote chip mixed with requests to unmapped chip IDs
  val legalReqs = otherChipIds.flatMap { cid => Seq.fill(reqsPerChip) {
    val size = if (rand.nextInt(4) == 0) 6 else 3 // some 8-beat bursts
    TLRequestDescriptor(randAddr(cid, 1 << size), isWrite = rand.nextBoolean(), data = BigInt(64, rand), size = size)
  }}
  val illegalReqs = unmappedChipIds.flatMap { cid => Seq(
    TLRequestDescriptor(randAddr(cid), isWrite = rand.nextBoolean(), data = BigInt(64, rand), expectDenied = true),
    TLRequestDescriptor(randAddr(cid, 64), isWrite = rand.nextBoolean(), data = BigInt(64, rand), size = 6, expectDenied = true),
  )}
  val dataReqs: Seq[TLRequestDescriptor] = rand.shuffle(legalReqs ++ illegalReqs)

  // Phase 4: check and clear the debug CSRs
  val nIllegal = preReqs.size + illegalReqs.size
  val lastIllegal = dataReqs.filter(_.expectDenied).last
  val csrReqs: Seq[TLRequestDescriptor] = Seq(
    TLRequestDescriptor(debugBase + 0 * beatBytes, isWrite = false, expectData = Some(1)),
    TLRequestDescriptor(debugBase + 1 * beatBytes, isWrite = false, expectData = Some(nIllegal)),
    TLRequestDescriptor(debugBase + 2 * beatBytes, isWrite = false, expectData = Some(lastIllegal.address)),
    TLRequestDescriptor(debugBase + 3 * beatBytes, isWrite = false, expectData = Some(if (lastIllegal.isWrite) 0 else 4)),
    // Writing 0 must not clear the sticky bit
    TLRequestDescriptor(debugBase + 0 * beatBytes, isWrite = true, data = 0),
    TLRequestDescriptor(debugBase + 0 * beatBytes, isWrite = false, expectData = Some(1)),
    TLRequestDescriptor(debugBase + 0 * beatBytes, isWrite = true, data = 1),
    TLRequestDescriptor(debugBase + 0 * beatBytes, isWrite = false, expectData = Some(0)),
    TLRequestDescriptor(debugBase + 1 * beatBytes, isWrite = true, data = 0),
    TLRequestDescriptor(debugBase + 1 * beatBytes, isWrite = false, expectData = Some(0)),
  )

  // Determine expected port for each legal request based on its address tag
  val chipIdToPort: Map[Int, Int] = tableData.map { case (cid, port) => cid -> port }.toMap
  def reqPort(r: TLRequestDescriptor): Int = chipIdToPort((r.address >> offsetBits).toInt)

  // Partition legal requests by port, preserving order within each port
  val reqsByPort: Seq[Seq[TLRequestDescriptor]] = Seq.tabulate(nPorts) { port =>
    dataReqs.filter(r => !r.expectDenied && reqPort(r) == port)
  }

  val pre_driver  = LazyModule(new OffchipRouterTestDriver(preReqs))
  val mmio_driver = LazyModule(new OffchipRouterTestDriver(mmioReqs))
  val driver      = LazyModule(new OffchipRouterTestDriver(dataReqs, nSources = 4))
  val csr_driver  = LazyModule(new OffchipRouterTestDriver(csrReqs))

  val checkers = Seq.tabulate(nPorts) { id =>
    LazyModule(new OffchipRouterTestChecker(id, reqsByPort(id)))
  }

  val data_xbar = LazyModule(new TLXbar)
  val mmio_xbar = LazyModule(new TLXbar)
  data_xbar.node := pre_driver.node
  data_xbar.node := driver.node
  mmio_xbar.node := mmio_driver.node
  mmio_xbar.node := csr_driver.node

  router.node := TLBuffer() := data_xbar.node
  router.routing_table_node := TLBuffer() := mmio_xbar.node
  checkers.zipWithIndex.foreach { case (c, i) =>
    // No buffer on the stalled port, so the router sees a.ready low on port 0
    if (avoidPort0 && i == 0) { c.node := router.node } else { c.node := TLBuffer() := router.node }
  }

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) {
    val io = IO(new Bundle {
      val finished = Output(Bool())
    })

    pre_driver.module.io.start := true.B
    mmio_driver.module.io.start := pre_driver.module.io.finished

    val mmioFinished = mmio_driver.module.io.finished
    when (mmioFinished) {
      assert(router.module.io.chip_id(0) === chipId.U, "Chip ID mismatch after programming")
    }

    driver.module.io.start := mmioFinished
    csr_driver.module.io.start := driver.module.io.finished

    io.finished := csr_driver.module.io.finished && checkers.map(_.module.io.finished).reduce(_ && _)
  }
}

class OffchipRouterTestWrapper(nChips: Int, nPorts: Int, reqsPerChip: Int = 4, avoidPort0: Boolean = false, seed: Long = 0, timeout: Int = 32768)(implicit p: Parameters) extends UnitTest(timeout) {
  val test = Module(LazyModule(new OffchipRouterTest(nChips, nPorts, reqsPerChip, avoidPort0, seed)).module)
  io.finished := test.io.finished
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
      Module(new OffchipRouterTestWrapper(nChips = 4, nPorts = 2, seed = 1)),
      Module(new OffchipRouterTestWrapper(nChips = 8, nPorts = 3, reqsPerChip = 8, seed = 2)),
      Module(new OffchipRouterTestWrapper(nChips = 4, nPorts = 3, avoidPort0 = true, seed = 3))
    )
}
