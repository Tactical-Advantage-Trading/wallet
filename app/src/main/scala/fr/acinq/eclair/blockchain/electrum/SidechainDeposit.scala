package fr.acinq.eclair.blockchain.electrum
import scodec.bits.ByteVector
import fr.acinq.bitcoin._


object SidechainDeposit {
  // Keeps the payload a direct push
  final val MAX_ADDRESS_LENGTH = 75

  // OP_NOP8 OP_PUSHBYTES_1 <slot> OP_TRUE
  def treasuryScript(slot: Int): ByteVector = {
    require(slot >= 0 && slot <= 255, "Slot must be 1 byte")
    ByteVector(0xb7, 0x01, slot, 0x51)
  }

  def addressScript(sideAddress: String): ByteVector = {
    val payload = ByteVector.view(sideAddress getBytes "UTF-8")
    require(payload.nonEmpty && payload.length <= MAX_ADDRESS_LENGTH)
    Script.write(OP_RETURN :: OP_PUSHDATA(payload) :: Nil)
  }

  def withSlotAndChecksum(slot: Int, sideAddress: String): String = {
    val base = s"s${slot}_${sideAddress}_"
    val bytes = ByteVector.view(base getBytes "UTF-8")
    base + Crypto.sha256(bytes).toHex.take(6)
  }
}