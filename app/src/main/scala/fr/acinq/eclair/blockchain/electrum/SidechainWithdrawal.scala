package fr.acinq.eclair.blockchain.electrum

import fr.acinq.bitcoin._
import scodec.bits.{ByteVector, HexStringSyntax}
import trading.tacticaladvantage.Tools.\


// A sidechain pays out with a bundle: a tx with no inputs, a fee commitment in output 0 and payouts in the rest
// While miners vote only its hash (m6id) is on chain, in a coinbase of a block where it was proposed
// Once voted in, a miner adds treasury inputs, replaces output 0 with treasury change and mines it

object SidechainWithdrawal {
  type SideChainNum2M6id = (Int, ByteVector32)
  // OP_RETURN OP_PUSHBYTES_37 <tag> <slot> <m6id>
  private val proposalPrefix = hex"6a25d45aa943"
  // OP_RETURN OP_PUSHBYTES_8 <fee>
  private val feePrefix = hex"6a08"
  final val MAX_AGE = 12096

  sealed trait Status
  case object NotProposed extends Status
  case class Voting(earliestPayoutHeight: Int, lastPayoutHeight: Int) extends Status
  case class Paid(txid: ByteVector32) extends Status
  case object Failed extends Status

  def proposedBundles(coinbase: Transaction): Seq[SideChainNum2M6id] = coinbase.txOut.map(_.publicKeyScript).collect {
    case script if script.length == 7 + 32 && script.startsWith(proposalPrefix) => (script(6) & 0xff) -> ByteVector32(script drop 7)
  }

  def status(proposedAt: Option[Int], paidBy: Option[ByteVector32], tipHeight: Int): Status = (paidBy, proposedAt) match {
    case None \ Some(height) if tipHeight - height <= MAX_AGE => Voting(height + MAX_AGE / 2, height + MAX_AGE)
    case Some(txid) \ _ => Paid(txid)
    case None \ _ => Failed
    case _ => NotProposed
  }

  object BlindedBundle {
    private val noWitness = Protocol.PROTOCOL_VERSION | Transaction.SERIALIZE_TRANSACTION_NO_WITNESS

    def read(raw: ByteVector): BlindedBundle = {
      // Some serializers put a segwit marker and flag into a tx with no inputs
      // valid bundle has at least 2 outputs so this can not be confused with an output count
      val legacy = if (raw.slice(4, 6) == hex"0001") raw.take(4) ++ raw.drop(6) else raw
      val tx = Transaction.read(legacy.toArray, noWitness)

      require(tx.txIn.isEmpty, "Bundle must have no inputs")
      require(Transaction.write(tx, noWitness) == legacy, "Bundle has excessive data")
      require(tx.txOut.size > 1 && tx.txOut.map(_.amount).sum > Satoshi(0L), "Bundle pays nothing")
      // Miners rebuild exactly this form to get m6id from a mined tx, bundle with any other fee encoding can never be paid
      val isFeeValid = tx.txOut.head.amount == Satoshi(0L) && tx.txOut.head.publicKeyScript.length == 10 && tx.txOut.head.publicKeyScript.startsWith(feePrefix)
      require(isFeeValid && BlindedBundle(tx).fee >= Satoshi(0L), "Bundle has an invalid fee commitment")
      BlindedBundle(tx)
    }
  }

  case class BlindedBundle(tx: Transaction) {
    lazy val fee: Satoshi = tx.txOut.head.publicKeyScript.drop(2).toLong(signed = true).sat
    lazy val bin: ByteVector = Transaction.write(tx, BlindedBundle.noWitness)
    lazy val payouts: Seq[TxOut] = tx.txOut.tail
    lazy val m6id: ByteVector32 = tx.hash

    def isPaidBy(slot: Int, mined: Transaction): Boolean =
      mined.txIn.nonEmpty && mined.txOut.nonEmpty && mined.txOut.tail == payouts &&
      mined.txIn.forall(txIn => txIn.signatureScript.isEmpty && txIn.witness.isNull) &&
      mined.txOut.head.publicKeyScript == SidechainDeposit.treasuryScript(slot) &&
      mined.version == tx.version && mined.lockTime == tx.lockTime
  }
}
