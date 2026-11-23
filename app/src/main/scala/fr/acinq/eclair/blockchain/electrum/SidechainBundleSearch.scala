package fr.acinq.eclair.blockchain.electrum

import akka.actor.{FSM, PoisonPill}
import fr.acinq.bitcoin.{BlockHeader, ByteVector32, Transaction}
import fr.acinq.eclair.blockchain.electrum.Blockchain.RETARGETING_PERIOD
import fr.acinq.eclair.blockchain.electrum.ElectrumWallet.{SYNCING, TransactionReceived, WAITING_TIP}
import fr.acinq.eclair.blockchain.electrum.SidechainBundleSearch._
import fr.acinq.eclair.blockchain.electrum.SidechainWithdrawal.{BlindedBundle, MAX_AGE, SideChainNum2M6id}
import fr.acinq.eclair.wire.CommonCodecs.bytes32
import scodec.Codec
import scodec.codecs._
import trading.tacticaladvantage.Tools.{Any2Some, \}

import scala.concurrent.duration.DurationInt
import com.softwaremill.quicklens._


object SidechainBundleSearch {
  // Proposal can not be found below scanFrom, a mainchain height known when bundle was created is a good value
  // payout is seen through wallet transactions, so a bundle which pays nothing to our wallets will never become paid
  case class Watch(slot: Int, bundle: BlindedBundle, scanFrom: Int)
  case class Unwatch(slot: Int, m6id: ByteVector32)

  // Published on each change
  case class WatchedBundle(slot: Int, bundle: BlindedBundle, scanFrom: Int, scannedTo: Int, proposedAt: Option[Int] = None, paidBy: Option[ByteVector32] = None) {
    def status(tipHeight: Int): SidechainWithdrawal.Status = SidechainWithdrawal.status(proposedAt, paidBy, tipHeight)
    def reset: WatchedBundle = copy(scannedTo = scanFrom - 1, proposedAt = None, paidBy = None)
    def needsScan: Boolean = proposedAt.isEmpty && paidBy.isEmpty
    def key: SideChainNum2M6id = (slot, bundle.m6id)
  }

  type Bundles = Map[SideChainNum2M6id, WatchedBundle]
  case class Data(bundles: Bundles, chain: Option[Blockchain] = None, txids: Map[ByteVector32, Int] = Map.empty) {
    def withBundles(updated: Iterable[WatchedBundle] = Nil): Data = copy(bundles = bundles ++ updated.map(wb => wb.key -> wb).toMap)
  }

  private val blindedBundleCodec =
    variableSizeBytesLong(uint32, bytes)
      .xmap[BlindedBundle](BlindedBundle.read, _.bin)

  private val watchedBundleCodec = {
    (uint8 withContext "slot") ::
      (blindedBundleCodec withContext "bundle") ::
      (int32 withContext "scanFrom") ::
      (int32 withContext "scannedTo") ::
      (optional(bool, int32) withContext "proposedAt") ::
      (optional(bool, bytes32) withContext "paidBy")
  }.as[WatchedBundle]

  val codec: Codec[Bundles] =
    listOfN(uint16, watchedBundleCodec).xmap(
      f = _.map(wb => wb.key -> wb).toMap,
      g = _.values.toList
    )
}

class SidechainBundleSearch(electrum: Electrum) extends FSM[ElectrumWallet.State, Data] {
  context.system.eventStream.subscribe(channel = classOf[TransactionReceived], subscriber = self)
  context.system.eventStream.subscribe(channel = classOf[ChainSyncEvent], subscriber = self)
  context.system.eventStream.subscribe(channel = classOf[Blockchain], subscriber = self)
  electrum.pool ! ElectrumClient.AddStatusListener(self)

  {
    val bundles = electrum.params.dataDb.tryGetSideBundles
    val data = Data(bundles getOrElse Map.empty)
    startWith(WAITING_TIP, data)
  }

  def headerAt(chain: Blockchain, height: Int): Option[BlockHeader] =
    chain.getHeader(height) orElse electrum.params.dataDb.getHeader(height)

  def publishAndPersist(data: Data, changed: Iterable[WatchedBundle] = Nil): Unit = {
    for (change <- changed) context.system.eventStream.publish(change)
    electrum.params.dataDb.putSideBundles(data.bundles)
  }

  def proceed(data: Data): State = {
    // Coinbases are checked by going up from the lowest height
    // not yet seen by those still waiting for proposal

    val next = for {
      chain <- data.chain
      heights = data.bundles.values.filter(_.needsScan).map(_.scannedTo + 1)
      if heights.nonEmpty && heights.min <= chain.height
    } yield (chain, heights.min)

    next match {
      case Some(chain \ height) if headerAt(chain, height).isEmpty =>
        // This header is too old to be stored locally, we will be back here once it is obtained and chain is published again
        electrum.sync ! ElectrumClient.GetHeaders(height / RETARGETING_PERIOD * RETARGETING_PERIOD, RETARGETING_PERIOD)
        goto(WAITING_TIP) using data

      case Some(_ \ height) =>
        // Position is known, now get txid and then transaction itself
        electrum.pool ! ElectrumClient.GetTransactionIdFromPosition(height)
        goto(SYNCING) using data

      case None =>
        goto(WAITING_TIP) using data
    }
  }

  when(WAITING_TIP) {
    case Event(chain: Blockchain, data) =>
      val data1 = data.copy(chain = chain.asSome)
      proceed(data1)
  }

  when(SYNCING, stateTimeout = 1.minute) {
    case Event(chain: Blockchain, data) =>
      stay using data.copy(chain = chain.asSome)

    case Event(msg: ElectrumClient.GetTransactionIdFromPositionResponse, data) =>
      val header: Blockchain => Option[BlockHeader] = headerAt(_: Blockchain, msg.height)
      val isValid = data.chain.flatMap(header).exists(_.hashMerkleRoot == msg.hashMerkleRoot)

      if (isValid) {
        electrum.pool ! ElectrumClient.GetTransaction(msg.txid)
        val mapping = Map(msg.txid -> msg.height)
        stay using data.copy(txids = mapping)
      } else {
        // Not much we can do in this case, hope it will resolve with a different peer
        goto(WAITING_TIP) using data.copy(txids = Map.empty) replying PoisonPill
      }

    case Event(msg: ElectrumClient.GetTransactionResponse, data) if data.txids.contains(msg.tx.txid) =>
      val proposed = SidechainWithdrawal.proposedBundles(msg.tx).toSet
      val height = data.txids(msg.tx.txid)

      // A bundle added while this request was in flight may have a lower start height, it must not skip anything
      val scanned = data.bundles.values.filter(wb => wb.needsScan && wb.scannedTo == height - 1).modify(_.each.scannedTo) setTo height
      val found = for (wb <- scanned if proposed contains wb.key) yield wb.copy(proposedAt = height.asSome)
      val data1 = data.withBundles(scanned ++ found).copy(txids = Map.empty)
      val state1 = proceed(data1)

      // A long scan is saved from time to time so it does not start from scratch after restart
      if (found.nonEmpty || state1.stateName == WAITING_TIP || height % 100 == 0) publishAndPersist(data1, found)
      state1

    case Event(StateTimeout | _: ElectrumClient.ServerError, data) =>
      goto(WAITING_TIP) using data.copy(txids = Map.empty)
  }

  whenUnhandled {
    case Event(event: TransactionReceived, data) =>
      val isPaid: WatchedBundle => Boolean = wb => wb.paidBy.isEmpty && wb.bundle.isPaidBy(wb.slot, event.tx)
      val paid = data.bundles.values.filter(isPaid).modify(_.each.paidBy) setTo event.tx.txid.asSome

      val data1 = data.withBundles(paid)
      if (paid.nonEmpty) publishAndPersist(data1, paid)
      stay using data1

    case Event(Watch(slot, bundle, scanFrom), data) if !data.bundles.contains(slot -> bundle.m6id) =>
      val isPaid = bundle.isPaidBy(slot, _: Transaction)

      // Bundle may be added late, its payout could already be in our wallets
      val paidBy = electrum.specs.values.flatMap(_.data.transactions.values).find(isPaid).map(_.txid)
      val scanFrom1 = data.chain.map(_.height - MAX_AGE).getOrElse(scanFrom) max scanFrom
      val wb = WatchedBundle(slot, bundle, scanFrom1, scanFrom1 - 1, None, paidBy)

      val data1 = data.withBundles(wb :: Nil)
      publishAndPersist(data1, changed = wb :: Nil)
      if (stateName == WAITING_TIP) proceed(data1)
      else stay using data1

    case Event(Unwatch(slot, m6id), data) =>
      val bundles1 = data.bundles - (slot -> m6id)
      val data1 = data.copy(bundles = bundles1)
      publishAndPersist(data1)
      stay using data1

    case Event(ElectrumClient.ElectrumDisconnected, data) =>
      goto(WAITING_TIP) using data.copy(txids = Map.empty)

    case Event(ChainReorganized, data) =>
      // Wallets will reload their transactions too, so payouts will be seen again
      val data1 = Data(bundles = Map.empty) withBundles data.bundles.values.map(_.reset)
      publishAndPersist(data1, data1.bundles.values)
      goto(WAITING_TIP) using data1

    case _ =>
      stay
  }

  initialize
}
