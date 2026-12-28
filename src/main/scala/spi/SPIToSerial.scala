package testchipip.spi

import chisel3._
import chisel3.util._
import freechips.rocketchip.util._
import testchipip.serdes.{SerialIO}

class SPISubordinateIO extends Bundle {
  val sck  = Input(Bool())
  val mosi = Input(Bool())
  val miso = Output(Bool())
  val csn  = Input(Bool())
}

class SPIToSerial(nEntries: Int, maxBytes: Int = 4096) extends Module {
  val io = IO(new Bundle {
    val spi = new SPISubordinateIO
    val serial = new SerialIO(8)
    val dropped = Output(Bool())
  })

  val headerSize = 20
  val rxclk = io.spi.sck.asClock
  val txclk = (!io.spi.sck).asClock
  val spi_rst = io.spi.csn.asAsyncReset
  val rxq = Module(new AsyncQueue(UInt(8.W), AsyncQueueParams(depth = nEntries)))
  val txq = Module(new AsyncQueue(UInt(9.W), AsyncQueueParams(depth = nEntries)))
  rxq.io.enq_clock := rxclk
  rxq.io.enq_reset := reset
  rxq.io.deq_clock := clock
  rxq.io.deq_reset := reset
  txq.io.enq_clock := clock
  txq.io.enq_reset := reset
  txq.io.deq_clock := txclk
  txq.io.deq_reset := reset

  // Pass on the request, but not the bytes that the host clocks after it to get the reply
  withClockAndReset(rxclk, spi_rst) {
    val (_, lastBit) = Counter(true.B, 8)
    val data = Reg(UInt(8.W))
    data := Cat(data(6, 0), io.spi.mosi)

    val count = RegInit(0.U(log2Ceil(headerSize + maxBytes + 1).W))
    val write = Reg(Bool())
    val len = Reg(UInt(64.W))
    val inHeader = count < headerSize.U
    val offset = count - headerSize.U
    val inData = write && offset < maxBytes.U && (offset >> 2) <= len
    rxq.io.enq.valid := RegNext(lastBit, false.B) && (inHeader || inData)
    rxq.io.enq.bits := data
    when (rxq.io.enq.valid) {
      assert(rxq.io.enq.ready)
      count := count + 1.U
      when (count === 0.U) { write := data =/= 0.U }
      when (inHeader) { len := Cat(data, len(63, 8)) }
    }
  }

  // SPI has no flow control, so whole requests and replies are buffered
  val rxBuf = Queue(rxq.io.deq, headerSize + maxBytes)
  val rspBuf = Module(new Queue(UInt(8.W), maxBytes))
  rspBuf.io.enq <> io.serial.in

  // A frame that is too long, or that CSn cuts off, silences the port until reset. The last header byte of
  // a frame that is too long is held back, so TSI never acts on it.
  val hdrBytes = RegInit(0.U(log2Ceil(headerSize + 1).W))
  val len = Reg(UInt(64.W))
  val nextLen = Cat(rxBuf.bits, len(63, 8))
  val lastHdrByte = hdrBytes === (headerSize - 1).U
  val tooLong = rxBuf.valid && lastHdrByte && nextLen >= (maxBytes / 4).U
  val cutOff = SynchronizerShiftReg(io.spi.csn, 3) && hdrBytes =/= 0.U
  val dropped = RegInit(false.B)
  when (tooLong || cutOff) { dropped := true.B }
  io.dropped := dropped
  io.serial.out.valid := rxBuf.valid && !tooLong && !dropped
  io.serial.out.bits := rxBuf.bits
  rxBuf.ready := io.serial.out.ready || dropped

  val left = Reg(UInt(log2Ceil(maxBytes + 1).W)) // write data to forward or read data to collect
  when (io.serial.out.fire && hdrBytes =/= headerSize.U) {
    hdrBytes := hdrBytes + 1.U
    len := nextLen
    when (lastHdrByte) { left := (nextLen +& 1.U) << 2 }
  }.elsewhen (io.serial.out.fire || io.serial.in.fire) {
    left := left - 1.U
  }

  // The reply is 0x88 and any read data. Bit 8 marks its last byte.
  val replying = hdrBytes === headerSize.U && left === 0.U
  val marked = RegInit(false.B)
  txq.io.enq.valid := replying && (!marked || rspBuf.io.deq.valid)
  txq.io.enq.bits := Mux(marked,
    Cat(rspBuf.io.count === 1.U, rspBuf.io.deq.bits),
    Cat(rspBuf.io.count === 0.U, 0x88.U(8.W)))
  rspBuf.io.deq.ready := replying && marked && txq.io.enq.ready
  when (txq.io.enq.fire) { marked := true.B }

  val sent = withClockAndReset(txclk, spi_rst) {
    val (_, lastBit) = Counter(true.B, 8)
    val data = RegInit(0.U(8.W))
    data := Mux(lastBit, Mux(txq.io.deq.valid, txq.io.deq.bits(7, 0), 0.U), data << 1)
    io.spi.miso := data(7) && !dropped
    txq.io.deq.ready := lastBit
    val sent = RegInit(false.B)
    when (txq.io.deq.fire && txq.io.deq.bits(8)) { sent := true.B }
    sent
  }
  when (SynchronizerShiftReg(sent, 3)) {
    hdrBytes := 0.U
    marked := false.B
  }
}
