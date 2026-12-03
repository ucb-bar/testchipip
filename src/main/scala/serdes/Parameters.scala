package testchipip.serdes

import chisel3._
import chisel3.util._
import freechips.rocketchip.diplomacy._
import org.chipsalliance.cde.config._
import freechips.rocketchip.tilelink._
import testchipip.soc.ChipletIO

trait SerialPhyParams {
  val phitWidth: Int
  val flitWidth: Int
  val flitBufferSz: Int
  def genIO: ChipletIO
}

case class DecoupledInternalSyncSerialPhyParams(
  phitWidth: Int = 4,
  flitWidth: Int = 16,
  freqMHz: Int = 100,
  flitBufferSz: Int = 8) extends SerialPhyParams {
  def genIO = new DecoupledInternalSyncPhitIO(phitWidth)
}

case class DecoupledExternalSyncSerialPhyParams(
  phitWidth: Int = 4,
  flitWidth: Int = 16,
  flitBufferSz: Int = 8) extends SerialPhyParams {
  def genIO = new DecoupledExternalSyncPhitIO(phitWidth)
}

case class CreditedSourceSyncSerialPhyParams(
  phitWidth: Int = 4,
  flitWidth: Int = 16,
  freqMHz: Int = 100,
  genClock: Boolean = true,
  flitBufferSz: Int = 16) extends SerialPhyParams {
  def genIO = new CreditedSourceSyncPhitIO(phitWidth, genClock=genClock)
}

