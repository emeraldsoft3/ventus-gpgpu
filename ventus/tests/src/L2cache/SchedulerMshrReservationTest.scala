package L2cache

import chisel3._
import chiseltest._
import freechips.rocketchip.tilelink.TLMessages._
import org.scalatest.freespec.AnyFreeSpec

class SchedulerMshrReservationTest extends AnyFreeSpec with ChiselScalatestTester {
  private val testParams = InclusiveCacheParameters_lite(
    cache = CacheParameters(
      level = 2,
      ways = 2,
      sets = 2,
      l2cs = 1,
      blockBytes = 16,
      beatBytes = 16
    ),
    micro = InclusiveCacheMicroParameters(
      writeBytes = 1,
      memCycles = 2,
      portFactor = 2,
      num_warp = 2,
      num_sm = 1,
      num_sm_in_cluster = 1,
      num_cluster = 1,
      NMshrEntry = 2,
      NSets = 2
    ),
    control = false,
    mmu = false
  )

  private def initDut(dut: Scheduler): Unit = {
    dut.io.in_a.valid.poke(false.B)
    dut.io.in_a.bits.opcode.poke(0.U)
    dut.io.in_a.bits.size.poke(0.U)
    dut.io.in_a.bits.source.poke(0.U)
    dut.io.in_a.bits.address.poke(0.U)
    dut.io.in_a.bits.mask.poke(0.U)
    dut.io.in_a.bits.data.poke(0.U)
    dut.io.in_a.bits.param.poke(0.U)
    dut.io.in_d.ready.poke(true.B)
    dut.io.out_a.ready.poke(true.B)
    dut.io.out_d.valid.poke(false.B)
    dut.io.out_d.bits.opcode.poke(0.U)
    dut.io.out_d.bits.size.poke(0.U)
    dut.io.out_d.bits.source.poke(0.U)
    dut.io.out_d.bits.data.poke(0.U)
    dut.io.out_d.bits.param.poke(0.U)
  }

  "L2 Scheduler reserves free MSHR for pending primary miss and stalls 3rd distinct miss until freed" in {
    test(new Scheduler(testParams)).withAnnotations(Seq()) { dut =>
      initDut(dut)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      var cycles = 0
      while (!dut.io.in_a.ready.peek().litToBoolean && cycles < 32) {
        dut.clock.step(1)
        cycles += 1
      }
      assert(dut.io.in_a.ready.peek().litToBoolean, "Scheduler must be ready after wipe")

      // 1. Issue 2 distinct primary Get misses (0x20 and 0x40) to occupy both MSHRs
      dut.io.in_a.valid.poke(true.B)
      dut.io.in_a.bits.opcode.poke(Get)
      dut.io.in_a.bits.source.poke(1.U)
      dut.io.in_a.bits.address.poke(0x20.U)
      dut.io.in_a.bits.mask.poke(0xffff.U)
      dut.clock.step()

      dut.io.in_a.bits.source.poke(2.U)
      dut.io.in_a.bits.address.poke(0x40.U)
      dut.clock.step()
      dut.io.in_a.valid.poke(false.B)

      // Collect the 2 out_a Gets
      var getSources = Seq.empty[BigInt]
      for (_ <- 0 until 20) {
        if (dut.io.out_a.valid.peek().litToBoolean && dut.io.out_a.bits.opcode.peek().litValue == Get.litValue) {
          getSources = getSources :+ dut.io.out_a.bits.source.peek().litValue
        }
        dut.clock.step()
      }
      assert(getSources.size == 2, s"Expected 2 primary Get misses on out_a, got ${getSources.size}")

      // 2. Issue a 3rd distinct primary Get miss (0x60) while both MSHRs are occupied
      dut.io.in_a.valid.poke(true.B)
      dut.io.in_a.bits.source.poke(3.U)
      dut.io.in_a.bits.address.poke(0x60.U)
      var thirdEmittedEarly = false
      for (_ <- 0 until 10) {
        if (dut.io.out_a.valid.peek().litToBoolean && dut.io.out_a.bits.address.peek().litValue == 0x60) {
          thirdEmittedEarly = true
        }
        dut.clock.step()
      }
      assert(!thirdEmittedEarly, "3rd distinct primary miss must NOT be emitted while both MSHRs are full")

      // 3. Free MSHR 0 by delivering AccessAckData for getSources.head
      dut.io.out_d.valid.poke(true.B)
      dut.io.out_d.bits.opcode.poke(AccessAckData)
      dut.io.out_d.bits.source.poke(getSources.head.U)
      dut.io.out_d.bits.data.poke("h12345678".U)
      dut.clock.step()
      dut.io.out_d.valid.poke(false.B)

      var thirdEmittedAfterFree = false
      for (_ <- 0 until 25) {
        if (dut.io.out_a.valid.peek().litToBoolean && dut.io.out_a.bits.address.peek().litValue == 0x60) {
          thirdEmittedAfterFree = true
        }
        dut.clock.step()
      }
      dut.io.in_a.valid.poke(false.B)
      assert(thirdEmittedAfterFree, "3rd distinct primary miss must be admitted and emitted once an MSHR is freed")
    }
  }
}
