package play.cache

import chisel3._
import chiseltest._
import org.scalatest.freespec.AnyFreeSpec
import L1Cache._

class SpecialMshrHandshakeTest extends AnyFreeSpec with ChiselScalatestTester {
  private def clearInputs(dut: SpecialMSHR): Unit = {
    dut.io.missReq.valid.poke(false.B)
    dut.io.missReq.bits.blockAddr.poke(0.U)
    dut.io.missReq.bits.targetInfo.poke(0.U)
    dut.io.missReq.bits.Type.poke(0.U)
    dut.io.missReq.bits.wordOffset.poke(0.U)
    dut.io.missReq.bits.instrId.poke(0.U)
    dut.io.missReqAsid.foreach(_.poke(0.U))
    dut.io.missRspIn.valid.poke(false.B)
    dut.io.missRspIn.bits.instrId.poke(0.U)
    dut.io.missRspOut.ready.poke(true.B)
    dut.io.stage1_ready.poke(true.B)
    dut.io.stage2_ready.poke(true.B)
  }

  "SpecialMSHR does not clear entry_valid when missRspIn is blocked by missReq.valid" in {
    test(new SpecialMSHR(bABits = 16, tIWidth = 8, InstrIdBits = 2, NMshrEntry = 4, AsidBits = 8)) { dut =>
      clearInputs(dut)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      // 1. Allocate entry 0 (Type = 1, blockAddr = 0x10, targetInfo = 0xaa)
      dut.io.missReq.valid.poke(true.B)
      dut.io.missReq.bits.blockAddr.poke(0x10.U)
      dut.io.missReq.bits.targetInfo.poke(0xaa.U)
      dut.io.missReq.bits.Type.poke(1.U)
      dut.clock.step()
      dut.io.missReq.valid.poke(false.B)
      assert(!dut.io.empty.peek().litToBoolean, "Entry 0 should be valid after allocation")

      // 2. Simultaneously assert missRspIn.valid (for entry 0) and missReq.valid (for blockAddr 0x20).
      // Because !io.missReq.valid gates missRspIn.ready, missRspIn must NOT fire, and entry 0 must
      // remain valid (not overwritten by a subsequent allocation).
      dut.io.missReq.valid.poke(true.B)
      dut.io.missReq.bits.blockAddr.poke(0x20.U)
      dut.io.missReq.bits.targetInfo.poke(0xbb.U)
      dut.io.missReq.bits.Type.poke(1.U)
      dut.io.missRspIn.valid.poke(true.B)
      dut.io.missRspIn.bits.instrId.poke(0.U)
      assert(!dut.io.missRspIn.ready.peek().litToBoolean, "missRspIn.ready must be false while missReq.valid is true")
      assert(!dut.io.missRspOut.valid.peek().litToBoolean, "missRspOut.valid must be false while missReq.valid is true")
      // Next free slot must be 1, not 0 (entry 0 is still valid), and probe for 0x10 would hit.
      dut.clock.step()

      // 3. Allocate a third request (0x30 -> 0xcc) while missRspIn is still waiting and missReq is still asserted.
      // With the bug, entry 0 was prematurely cleared on step 2, so this request would overwrite entry 0!
      dut.io.missReq.bits.blockAddr.poke(0x30.U)
      dut.io.missReq.bits.targetInfo.poke(0xcc.U)
      dut.io.missReq.bits.Type.poke(1.U)
      assert(dut.io.probeOut_st1.a_source.peek().litValue != 0, "Entry 0 must still be reserved until missRspIn fires")
      dut.clock.step()

      // 4. Drop missReq.valid so missRspIn fires for entry 0 and verify original metadata (0x10, 0xaa)
      dut.io.missReq.valid.poke(false.B)
      assert(dut.io.missRspIn.ready.peek().litToBoolean, "missRspIn.ready must assert once missReq.valid drops")
      dut.clock.step()
      dut.io.missRspIn.valid.poke(false.B)
      assert(dut.io.missRspOut.valid.peek().litToBoolean, "missRspOut.valid must assert 1 cycle after missRspIn.fire")
      assert(dut.io.missRspOut.bits.blockAddr.peek().litValue == 0x10, "Original blockAddr 0x10 must not be overwritten")
      assert(dut.io.missRspOut.bits.targetInfo.peek().litValue == 0xaa, "Original targetInfo 0xaa must not be overwritten")
      dut.clock.step()
    }
  }
}
