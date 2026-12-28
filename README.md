# testchipip

Useful IP components for chips.
BAR projects generally use these components with [chipyard](https://chipyard.readthedocs.io).

## ``testchipip.boot``
* ``BootAddrReg``: periphery device intended for use with testchipip/bootrom
* ``TileResetCtrl``: memory-mapped Tile-reset registers
* ``CustomBootPin``: I/O for setting non-default boot address to ``BootAddrReg``

## ``testchipip.clocking``
* ``ClockGates, ClockMuxes, ClockDividers``, etc.
* ``ResetSynchronizer``s

## ``testchipip.cosim``
* ``SpikeCosim``: Spike-based cosimulation model
* ``TraceIO``: Utilities for pulling instruction traces out of SoCs
* ``Dromajo``: DEPRECATED Dromajo cosimulation model

## ``testchipip.ctc``
* ``CTC``: Simple, 32-bit chip-to-chip interface
* ``CTCMem``: SerialRAM-like backing memory for CTC

## ``testchipip.dram``
* ``SimDRAM``: DRAMSim-backed AXI-4 memory model
* ``SimTLMem``: Magic TileLink memory

## ``testchipip.iceblk``
* ``IceBlk``: Peripheral block device for FireSim

## ``testchipip.serdes``
* ``GenericSerdesser``: Generic Decoupled bidirectional Serdes generators
* ``TLSerdesser``: TileLink bi-directional serializer
* ``PeripheryTLSerial``: Attaches TLSerdesser to chip buses
* ``SerialWidthAdapter``: Converts between serial interfaces of different widths

## ``testchipip.soc``
* ``OffchipBus``: Custom bus for interfacing with off-chip memory
* ``OffchipRouter``: Routes requests to the die-to-die ports
* ``Scratchpad``: TileLink SRAM-backed on-chip scratchpad memory
* ``SimDTM``: Simulation model for interacting with on-chip debug module
* ``TLNetwork``: DEPRECATED mechanism for creating a TileLink network-on-chip. Use Constellation NoC instead

## ``testchipip.spi``
* ``SimSPIFlashModel``: Simulation model for SPI flash memory
* ``SPIToSerial``: Converts SPI to a chip's serial interface, with the protocol under [TSI over SPI](#tsi-over-spi)

## ``testchipip.tsi``
* ``TSIToTileLink``: Converts a TSI master to a TileLink master
* ``SimTSI``: Simulation model for interacting with a TSI interface
* ``TSIHarness``: Utilities for attaching TSI-simulation devices to a TestHarness
* ``PeripheryUARTTSI``: Attaches a TSI-over-UART interface to a bringup FPGA or chip
* ``PeripherySPITSI``: Attaches a TSI-over-SPI interface to a bringup FPGA or chip

### TSI over SPI
Use SPI mode 0, most significant bit first. MISO needs its own wire, since the port drives it low while CSn is high. The bus must be 4 or 8 bytes wide and at least as fast as SCK. Lower CSn for one command, keep clocking until the reply ends, then raise CSn. Change CSn only while SCK is low, at least half an SCK period from either edge. Hold CSn high for at least 12 bus clocks between frames and after reset.

| Bytes | Content, least significant byte first |
| --- | --- |
| 0 to 3 | 0 for a read, 1 for a write |
| 4 to 11 | Address, a multiple of 4 |
| 12 to 19 | LEN, the number of 32-bit words minus one, at most 1023 (4 KiB) |
| 20 and up | Write data, if any |

The port sends zero bytes until the reply, which is 0x88 and then any read data. For a write, 0x88 means that ``TSIToTileLink`` has all the data, though its last TileLink write may still be pending.

A larger LEN or an early rise of CSn sets ``dropped`` and silences the port until a bus reset with CSn high and SCK low. A cut write may have reached memory in part. The port ignores a cut before the ninth rising edge of SCK, and may count a reply as complete once its last byte starts.

## ``testchipip.uart``
* ``UARTToSerial``: Converts UART to a chip's serial interface
* ``SimUART``: Simulation model for a chip's UART

## ``bootrom/``
* Custom BootROM for SoCs with extra bringup features

## ``uart_tsi``
* Host utility tool based on FESVR for interfacing with FPGA prototypes or test-chips using the TSI protocol over a UART physical interface

## Usage
Testchipip can be used in your project in one of two ways:
1) As an sbt subproject that depends on rocket-chip, as in [chipyard](https://github.com/ucb-bar/chipyard/)
2) As a maven dependency (e.g. write

```
libraryDependencies += "edu.berkeley.cs" %% "testchipip" % "1.0-020719-SNAPSHOT"
```
in your build.sbt). Check [sonatype](https://oss.sonatype.org/content/repositories/snapshots/edu/berkeley/cs/testchipip_2.12/) to see the latest published version.

