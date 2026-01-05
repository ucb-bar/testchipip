package testchipip.tsi

import chisel3._
import chisel3.util._
import chisel3.experimental.{IntParam}

import org.chipsalliance.cde.config.{Parameters, Field}
import freechips.rocketchip.subsystem._
import freechips.rocketchip.diplomacy._

import testchipip.serdes._
import testchipip.spi.{SPIToSerial, SPISubordinateIO}



case class SPITSIClientParams(
  tlbus: TLBusWrapperLocation = FBUS
)

case object SPITSIClientKey extends Field[Option[SPITSIClientParams]](None)

class SPITSIIO extends Bundle {
  val spi = new SPISubordinateIO
  val dropped = Output(Bool())
  val tsi2tl_state = Output(UInt())
}

// This trait adds a SPI port to the subsystem that transports TSI.
// It is supposed to be used for FPGA-harnesses or FPGA prototypes
// This should not be used for ASIC implemnetations
trait CanHavePeripherySPITSI { this: BaseSubsystem =>
  val spi_tsi = p(SPITSIClientKey).map { params =>
    val tlbus = locateTLBusWrapper(params.tlbus)
    val tsi2tl = tlbus { LazyModule(new TSIToTileLink) }
    tlbus.coupleFrom("spi_tsi") { _ := tsi2tl.node }
    val spi_bus_io = tlbus { InModuleBody {
      val spi_to_serial = Module(new SPIToSerial(nEntries=64))
      val width_adapter = Module(new SerialWidthAdapter(8, TSI.WIDTH))
      tsi2tl.module.io.tsi.flipConnect(width_adapter.io.wide)
      width_adapter.io.narrow.flipConnect(spi_to_serial.io.serial)
      val spi_tsi_io = IO(new SPITSIIO)
      spi_tsi_io.spi <> spi_to_serial.io.spi
      spi_tsi_io.dropped := spi_to_serial.io.dropped
      spi_tsi_io.tsi2tl_state := tsi2tl.module.io.state
      spi_tsi_io
    } }

    val spi_tsi_io = InModuleBody {
      val spi_tsi_io = IO(new SPITSIIO)
      spi_tsi_io <> spi_bus_io
      spi_tsi_io
    }
    spi_tsi_io
  }
}
