package L2cache

import chisel3._
import chiseltest._
import freechips.rocketchip.tilelink.TLMessages._
import org.scalatest.freespec.AnyFreeSpec

class L2DirBufferDuplicateEvictTest extends AnyFreeSpec with ChiselScalatestTester {
  private val params = InclusiveCacheParameters_lite(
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
    dut.io.in_a.bits.param.poke(0.U)
    dut.io.in_a.bits.size.poke(0.U)
    dut.io.in_a.bits.source.poke(0.U)
    dut.io.in_a.bits.address.poke(0.U)
    dut.io.in_a.bits.mask.poke(0.U)
    dut.io.in_a.bits.data.poke(0.U)
    dut.io.in_d.ready.poke(true.B)
    dut.io.out_a.ready.poke(true.B)
    dut.io.out_d.valid.poke(false.B)
    dut.io.out_d.bits.opcode.poke(0.U)
    dut.io.out_d.bits.param.poke(0.U)
    dut.io.out_d.bits.size.poke(0.U)
    dut.io.out_d.bits.source.poke(0.U)
    dut.io.out_d.bits.data.poke(0.U)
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

  "dirty victim eviction is enqueued into dir_result_buffer at most once even under result backpressure" in {
    test(new Scheduler(params)) { dut =>
      initDut(dut)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      var cycles = 0
      while (!dut.io.in_a.ready.peek().litToBoolean && cycles < 32) {
        dut.clock.step()
        cycles += 1
      }
      assert(dut.io.in_a.ready.peek().litToBoolean)

      // 1. Fill set 0 way 0 (0x20) and dirty it with 0xaaaaaaaa
      dut.io.in_a.valid.poke(true.B)
      dut.io.in_a.bits.opcode.poke(Get)
      dut.io.in_a.bits.source.poke(1.U)
      dut.io.in_a.bits.address.poke(0x20.U)
      dut.io.in_a.bits.mask.poke(0xffff.U)
      dut.clock.step()
      dut.io.in_a.valid.poke(false.B)
      val s1 = waitOutAGet(dut)
      sendRefillAndWaitInD(dut, s1, 1, BigInt("11111111", 16))
      dut.clock.step(2)

      dut.io.in_a.valid.poke(true.B)
      dut.io.in_a.bits.opcode.poke(PutFullData)
      dut.io.in_a.bits.source.poke(2.U)
      dut.io.in_a.bits.address.poke(0x20.U)
      dut.io.in_a.bits.mask.poke(0xffff.U)
      dut.io.in_a.bits.data.poke(BigInt("aaaaaaaa", 16).U)
      cycles = 0
      while (!dut.io.in_a.ready.peek().litToBoolean && cycles < 30) {
        dut.clock.step()
        cycles += 1
      }
      assert(dut.io.in_a.ready.peek().litToBoolean, "PutFullData 0x20 must be accepted")
      dut.clock.step()
      dut.io.in_a.valid.poke(false.B)
      cycles = 0
      while (!(dut.io.in_d.valid.peek().litToBoolean && dut.io.in_d.bits.source.peek().litValue == 2) && cycles < 30) {
        assert(!dut.io.out_a.valid.peek().litToBoolean, s"PutFullData 0x20 unexpectedly missed and emitted out_a op=${dut.io.out_a.bits.opcode.peek().litValue}")
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 30, "PutFullData 0x20 must complete")
      for (_ <- 0 until 6) {
        assert(!dut.io.out_a.valid.peek().litToBoolean, s"PutFullData 0x20 missed after in_d! out_a op=${dut.io.out_a.bits.opcode.peek().litValue} addr=0x${dut.io.out_a.bits.address.peek().litValue.toString(16)}")
        dut.clock.step()
      }

      // 2. Fill set 0 way 1 (0x40) and dirty it with 0xbbbbbbbb
      dut.io.in_a.valid.poke(true.B)
      dut.io.in_a.bits.opcode.poke(Get)
      dut.io.in_a.bits.source.poke(3.U)
      dut.io.in_a.bits.address.poke(0x40.U)
      dut.io.in_a.bits.mask.poke(0xffff.U)
      dut.clock.step()
      dut.io.in_a.valid.poke(false.B)
      val s3 = waitOutAGet(dut)
      sendRefillAndWaitInD(dut, s3, 3, BigInt("22222222", 16))
      dut.clock.step(2)

      dut.io.in_a.valid.poke(true.B)
      dut.io.in_a.bits.opcode.poke(PutFullData)
      dut.io.in_a.bits.source.poke(7.U)
      dut.io.in_a.bits.address.poke(0x40.U)
      dut.io.in_a.bits.mask.poke(0xffff.U)
      dut.io.in_a.bits.data.poke(BigInt("bbbbbbbb", 16).U)
      cycles = 0
      while (!dut.io.in_a.ready.peek().litToBoolean && cycles < 30) {
        dut.clock.step()
        cycles += 1
      }
      assert(dut.io.in_a.ready.peek().litToBoolean, "PutFullData 0x40 must be accepted")
      dut.clock.step()
      dut.io.in_a.valid.poke(false.B)
      cycles = 0
      while (!(dut.io.in_d.valid.peek().litToBoolean && dut.io.in_d.bits.source.peek().litValue == 7) && cycles < 30) {
        assert(!dut.io.out_a.valid.peek().litToBoolean, s"PutFullData 0x40 unexpectedly missed and emitted out_a op=${dut.io.out_a.bits.opcode.peek().litValue}")
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 30, "PutFullData 0x40 must complete")
      for (_ <- 0 until 6) {
        assert(!dut.io.out_a.valid.peek().litToBoolean, s"PutFullData 0x40 missed after in_d! out_a op=${dut.io.out_a.bits.opcode.peek().litValue} addr=0x${dut.io.out_a.bits.address.peek().litValue.toString(16)}")
        dut.clock.step()
      }

      // 3. Issue 0x60, 0x80, 0xa0 (set 0 evicting dirty victim(s))
      val pendingReqs = scala.collection.mutable.Queue((6, 0x60), (8, 0x80), (9, 0xa0))
      val wbCountByAddr = scala.collection.mutable.Map[BigInt, Int]().withDefaultValue(0)
      var outSources = Seq.empty[BigInt]
      var outALog = Seq.empty[String]
      for (c <- 0 until 240) {
        if (pendingReqs.nonEmpty) {
          val (src, addr) = pendingReqs.head
          dut.io.in_a.valid.poke(true.B)
          dut.io.in_a.bits.opcode.poke(Get)
          dut.io.in_a.bits.source.poke(src.U)
          dut.io.in_a.bits.address.poke(addr.U)
          if (dut.io.in_a.ready.peek().litToBoolean) {
            pendingReqs.dequeue()
          }
        } else {
          dut.io.in_a.valid.poke(false.B)
        }

        if (dut.io.out_a.valid.peek().litToBoolean) {
          val op = dut.io.out_a.bits.opcode.peek().litValue
          val addr = dut.io.out_a.bits.address.peek().litValue
          val src = dut.io.out_a.bits.source.peek().litValue
          outALog = outALog :+ s"c=$c op=$op addr=0x${addr.toString(16)} src=$src"
          if (op == PutFullData.litValue && (addr == 0x20 || addr == 0x40)) {
            wbCountByAddr(addr) = wbCountByAddr(addr) + 1
          } else if (op == Get.litValue) {
            outSources = outSources :+ src
          }
        }
        if (c >= 25 && c % 15 == 10 && outSources.nonEmpty) {
          dut.io.out_d.valid.poke(true.B)
          dut.io.out_d.bits.opcode.poke(AccessAckData)
          dut.io.out_d.bits.source.poke(outSources.head.U)
          dut.io.out_d.bits.data.poke(BigInt("33333333", 16).U)
          outSources = outSources.tail
        } else {
          dut.io.out_d.valid.poke(false.B)
        }
        dut.clock.step()
      }
      assert(pendingReqs.isEmpty, s"All misses must be admitted, remaining=$pendingReqs, outA=${outALog.mkString(", ")}")
      assert(wbCountByAddr.values.sum >= 1, s"At least one dirty set-0 victim must be written back, saw $wbCountByAddr, outA=${outALog.mkString(", ")}")
      assert(wbCountByAddr.values.forall(_ == 1), s"No dirty victim may be written back more than once, saw $wbCountByAddr")
    }
  }
}
