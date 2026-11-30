package L2cache

import chisel3._
import chiseltest._
import freechips.rocketchip.tilelink.TLMessages._
import org.scalatest.freespec.AnyFreeSpec

class SchedulerEvictWarTest extends AnyFreeSpec with ChiselScalatestTester {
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

  private def waitOutAGet(dut: Scheduler): BigInt = {
    var cycles = 0
    while (cycles < 30) {
      if (dut.io.out_a.valid.peek().litToBoolean && dut.io.out_a.bits.opcode.peek().litValue == Get.litValue) {
        val src = dut.io.out_a.bits.source.peek().litValue
        dut.clock.step()
        return src
      }
      dut.clock.step()
      cycles += 1
    }
    fail("Timed out waiting for out_a Get")
  }

  private def sendRefillAndWaitInD(dut: Scheduler, outSrc: BigInt, inSrc: Int, data: BigInt): Unit = {
    dut.io.out_d.valid.poke(true.B)
    dut.io.out_d.bits.opcode.poke(AccessAckData)
    dut.io.out_d.bits.source.poke(outSrc.U)
    dut.io.out_d.bits.data.poke(data.U)
    dut.clock.step()
    dut.io.out_d.valid.poke(false.B)

    var cycles = 0
    while (cycles < 30) {
      if (dut.io.in_d.valid.peek().litToBoolean && dut.io.in_d.bits.source.peek().litValue == inSrc) {
        dut.clock.step()
        return
      }
      dut.clock.step()
      cycles += 1
    }
    fail(s"Timed out waiting for in_d source $inSrc")
  }

  "L2 Scheduler orders dirty victim writeback before miss Get when evict read is pending" in {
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

      // 1. Fill set 0 way 0 (addr 0x20)
      dut.io.in_a.valid.poke(true.B)
      dut.io.in_a.bits.opcode.poke(Get)
      dut.io.in_a.bits.source.poke(1.U)
      dut.io.in_a.bits.address.poke(0x20.U)
      dut.io.in_a.bits.mask.poke(0xffff.U)
      dut.clock.step()
      dut.io.in_a.valid.poke(false.B)
      val s1 = waitOutAGet(dut)
      sendRefillAndWaitInD(dut, s1, 1, BigInt("11111111", 16))
      dut.clock.step(3)

      // 2. Write-hit 0x20 to make way 0 dirty with 0xaaaaaaaa
      dut.io.in_a.valid.poke(true.B)
      dut.io.in_a.bits.opcode.poke(PutFullData)
      dut.io.in_a.bits.source.poke(2.U)
      dut.io.in_a.bits.address.poke(0x20.U)
      dut.io.in_a.bits.mask.poke(0xffff.U)
      dut.io.in_a.bits.data.poke(BigInt("aaaaaaaa", 16).U)
      dut.clock.step()
      dut.io.in_a.valid.poke(false.B)
      cycles = 0
      while (!(dut.io.in_d.valid.peek().litToBoolean && dut.io.in_d.bits.source.peek().litValue == 2) && cycles < 30) {
        dut.clock.step()
        cycles += 1
      }
      dut.clock.step(3)

      // 3. Fill set 0 way 1 (addr 0x40)
      dut.io.in_a.valid.poke(true.B)
      dut.io.in_a.bits.opcode.poke(Get)
      dut.io.in_a.bits.source.poke(3.U)
      dut.io.in_a.bits.address.poke(0x40.U)
      dut.io.in_a.bits.mask.poke(0xffff.U)
      dut.clock.step()
      dut.io.in_a.valid.poke(false.B)
      val s3 = waitOutAGet(dut)
      sendRefillAndWaitInD(dut, s3, 3, BigInt("22222222", 16))
      dut.clock.step(3)

      // 4. Issue Get miss to 0x60 (set 0, tag 3) -> must evict dirty 0x20
      // Verify dirty victim PutFullData (0xaaaaaaaa) is emitted on out_a BEFORE miss Get (0x60)
      dut.io.in_a.valid.poke(true.B)
      dut.io.in_a.bits.opcode.poke(Get)
      dut.io.in_a.bits.source.poke(4.U)
      dut.io.in_a.bits.address.poke(0x60.U)
      dut.io.in_a.bits.mask.poke(0xffff.U)
      dut.clock.step()
      dut.io.in_a.valid.poke(false.B)

      var sawWb = false
      var sawMissGetBeforeWb = false
      var sawMissGetAfterWb = false
      for (_ <- 0 until 40) {
        if (dut.io.out_a.valid.peek().litToBoolean) {
          val op = dut.io.out_a.bits.opcode.peek().litValue
          val addr = dut.io.out_a.bits.address.peek().litValue
          if (op == PutFullData.litValue && addr == 0x20) {
            sawWb = true
            assert(dut.io.out_a.bits.data.peek().litValue == BigInt("aaaaaaaa", 16), "Victim writeback data must match dirty line")
          } else if (op == Get.litValue && addr == 0x60) {
            if (!sawWb) sawMissGetBeforeWb = true else sawMissGetAfterWb = true
          }
        }
        dut.clock.step()
      }
      assert(sawWb, "Dirty victim writeback must be emitted on out_a")
      assert(!sawMissGetBeforeWb, "Miss Get must NOT be emitted before dirty victim writeback")
      assert(sawMissGetAfterWb, "Miss Get must be emitted after dirty victim writeback")
    }
  }
}
