package trading.tacticaladvantage

import android.content.Intent
import android.content.pm.PackageManager
import android.net.Uri
import android.os.Bundle
import android.util.Patterns
import android.view.{View, ViewGroup}
import android.widget._
import androidx.appcompat.app.AlertDialog
import androidx.cardview.widget.CardView
import androidx.core.app.ActivityCompat
import androidx.recyclerview.widget.RecyclerView
import fr.acinq.bitcoin.DeterministicWallet.ExtendedPublicKey
import fr.acinq.bitcoin._
import fr.acinq.eclair._
import fr.acinq.eclair.blockchain.electrum.ElectrumWallet._
import fr.acinq.eclair.blockchain.electrum.{Blockchain, ElectrumWallet, WalletSpec}
import fr.acinq.eclair.blockchain.fee.FeeratePerByte
import org.apmem.tools.layouts.FlowLayout
import rx.lang.scala.Subscription
import spray.json._
import trading.tacticaladvantage.BaseActivity.StringOps
import trading.tacticaladvantage.LinkClient.{BTC, USDT, WithdrawSource}
import trading.tacticaladvantage.MainActivity._
import trading.tacticaladvantage.R.string._
import trading.tacticaladvantage.Tools._
import trading.tacticaladvantage.sqlite.{DbStreams, SQLiteTx}
import trading.tacticaladvantage.utils.ImplicitJsonFormats._
import trading.tacticaladvantage.utils._

import java.net.InetSocketAddress
import java.util.{Date, TimerTask}
import scala.concurrent.Future
import scala.concurrent.duration._
import scala.reflect.ClassTag
import scala.util.{Failure, Success}

object MainActivity {
  case class Accumulator(identities: Set[String], infos: Set[ItemDetails] = Set.empty) {
    def withInfo(info: CoinDetails): Accumulator = Accumulator(identities ++ info.relatedTxids, infos + info)
  }

  val DEFAULT_SHOW_ITEMS = 1
  var displayFullIxInfoHistory: Boolean = false
  var idsToDisplayAnyway: Set[String] = Set.empty
  var btcInfosToConsider: Iterable[CoinDetails] = Nil
  var ecxInfosToConsider: Iterable[CoinDetails] = Nil
  var allInfos: Seq[ItemDetails] = Nil
}

class MainActivity extends BaseActivity with MnemonicActivity with ExternalDataChecker { me =>
  lazy val paymentTypeIconIds = List(R.id.btcInOut, R.id.ecxInOut, R.id.inBoosted, R.id.outBoosted, R.id.outCancelled)
  lazy val contentWindow = findViewById(R.id.contentWindow).asInstanceOf[RelativeLayout]
  lazy val itemsList = findViewById(R.id.itemsList).asInstanceOf[ListView]

  lazy val expandContainer = getLayoutInflater.inflate(R.layout.frag_expand, null, false)
  lazy val expand = expandContainer.findViewById(R.id.expand).asInstanceOf[ImageButton]
  lazy val daysLeftRes = getResources getStringArray R.array.ta_days_left
  lazy val activeLoansRes = getResources getStringArray R.array.ta_loans

  lazy val walletCards = new WalletCardsViewHolder
  var openListItems = Set.empty[String]

  // PAYMENT LIST

  def loadRecent: Unit = {
    btcInfosToConsider = WalletApp.btc.txDataBag.listRecentTxs(10).map(SQLiteTx.reify)
    ecxInfosToConsider = WalletApp.ecx.txDataBag.listRecentTxs(10).map(SQLiteTx.reify)
    var dbInfos: Iterable[ItemDetails] = btcInfosToConsider ++ ecxInfosToConsider

    if (!displayFullIxInfoHistory) {
      // First, select a number of most recent chronological items to be displayed by default
      val sortedCandidates = dbInfos.toList.sortBy(_.seenAt)(Ordering[Long].reverse).take(DEFAULT_SHOW_ITEMS)

      // Then, we init accumulator with those
      val accumulator1 = Accumulator(idsToDisplayAnyway)
      val accumulator2 = sortedCandidates.foldLeft(accumulator1) {
        case (acc, info: CoinDetails) => acc.withInfo(info)
      }

      // Then see if any dropped ones should be displayed
      val accumulator3 = dbInfos.foldLeft(accumulator2) {
        case (acc, info: CoinDetails) if acc.identities.intersect(info.relatedTxids).nonEmpty => acc.withInfo(info)
        case (acc, info: CoinDetails) if idsToDisplayAnyway.contains(info.identity) => acc.withInfo(info)
        case (acc, info: CoinDetails) if !info.isConfirmed && !info.isDoubleSpent => acc.withInfo(info)
        case (acc, _) => acc
      }

      // Allows reduced list to grow (e.g. 3; got new tx; 4)
      idsToDisplayAnyway ++= accumulator3.identities
      dbInfos = accumulator3.infos
    }

    val displayed = WalletApp.pendingInfos.values ++ dbInfos
    allInfos = SemanticOrder.makeSemanticOrder(displayed.toList)
  }

  val paymentsAdapter: BaseAdapter = new BaseAdapter {
    override def getItem(pos: Int): ItemDetails = allInfos(pos)
    override def getItemId(position: Int): Long = position
    override def getCount: Int = allInfos.size

    override def getView(pos: Int, savedView: View, parent: ViewGroup): View = getItem(pos) match { case item =>
      val view = if (null == savedView) getLayoutInflater.inflate(R.layout.frag_payment_line, null) else savedView
      val holder = if (null == view.getTag) new PaymentLineViewHolder(view) else view.getTag.asInstanceOf[PaymentLineViewHolder]
      setVis(isVisible = !item.isSemanticOrderChild, holder.spacer)
      holder.updateDetails(item)
      view
    }
  }

  // BTC/USDT PAYMENT LINE

  // What happens after tx is generated and before user can send it?
  // Nothing by default, for TA deposits we need to inform a server first

  type ResponseToNothing = GenerateTxResponse => Unit
  type TxToSendProxy = (ResponseToNothing, SendView, AlertDialog) => ResponseToNothing
  val txToSendProxyNoop: TxToSendProxy = (fun, _, _) => response => fun(response)

  val txSendProxyTa: TxToSendProxy = (fun, sendView, alert) => response => {
    val listener = new LinkClient.Listener(id = "btc-deposit-intent") { self =>
      override def onResponse(args: Option[LinkClient.ResponseArguments] = None): Unit = {
        // We got a silent confirmation, no errors, can proceed further
        if (args.isEmpty) UITask(fun apply response).run
        onDisconnected
      }

      override def onDisconnected: Unit = {
        sendView.setInputEnabled(alert, isEnabled = true).run
        WalletApp.linkClient ! LinkClient.CmdRemove(self)
      }
    }

    alert setOnDismissListener onDismiss {
      val cmd = LinkClient.CmdRemove(listener)
      WalletApp.linkClient ! cmd
    }

    val intent = LinkClient.DepositIntent(BTC, response.tx.txid.toHex)
    WalletApp.linkClient ! LinkClient.Request(intent, listener.id)
    WalletApp.linkClient ! listener
  }

  class PaymentLineViewHolder(itemView: View) extends RecyclerView.ViewHolder(itemView) { self =>
    val stripe: utils.StripeBackground = itemView.findViewById(R.id.stripe).asInstanceOf[utils.StripeBackground]
    val extraInfo: FlowLayout = itemView.findViewById(R.id.extraInfo).asInstanceOf[FlowLayout]
    val statusIcon: ImageView = itemView.findViewById(R.id.statusIcon).asInstanceOf[ImageView]
    val amount: TextView = itemView.findViewById(R.id.amount).asInstanceOf[TextView]
    val meta: TextView = itemView.findViewById(R.id.meta).asInstanceOf[TextView]
    val spacer: View = itemView.findViewById(R.id.spacer)
    itemView.setTag(this)

    val paymentCardContainer: View = itemView.findViewById(R.id.paymentCardContainer)
    val paymentTypeIconViews: List[View] = paymentTypeIconIds.map(itemView.findViewById)
    val iconMap: Map[Int, View] = paymentTypeIconIds.zip(paymentTypeIconViews).toMap
    var currentGroup: NetworkWalletGroup = _
    var currentDetails: ItemDetails = _
    var lastVisibleIconId: Int = -1

    paymentCardContainer setOnClickListener onButtonTap {
      if (extraInfo.getVisibility == View.VISIBLE) collapse else expand
    }

    // CPFP / RBF

    private def randAccountKeyAddress(specs: Seq[WalletSpec] = Nil) = {
      val spec = ElectrumWallet.orderByImportance(candidates = specs).head
      val accountAddress = spec.data.keys.ewt.textAddress(spec.data randKey spec.data.keys.accountKeys)
      (currentGroup.electrum.addressToPubKeyScript(accountAddress), accountAddress)
    }

    def boostCPFP(info: CoinDetails): Unit = info.extPubs.flatMap(currentGroup.electrum.specs.get) match {
      case Nil => WalletApp.app.quickToast(error_no_wallet) case wallets => doBoostCPFP(wallets, info)
    }

    def doBoostCPFP(specs: Seq[WalletSpec], info: CoinDetails): Unit = {
      val (ourPubKeyScript, accountAddress) = randAccountKeyAddress(specs)
      val fromOuts = for (idx <- info.tx.txOut.indices) yield OutPoint(info.tx.hash, idx)
      val receivedMsat = info.receivedSat.toMilliSatoshi

      val sendView = new BtcSendView(currentGroup, specs, MAX_MSAT)
      val blockTarget = currentGroup.feeRates.info.onChainFeeConf.feeTargets.fundingBlockTarget
      val target = currentGroup.feeRates.info.onChainFeeConf.feeEstimator.getFeeratePerKw(blockTarget)
      lazy val feeView = new FeeView[GenerateTxResponse](currentGroup.fiatRates, FeeratePerByte(target), sendView.cpfpView.fvc) {
        rate = target

        worker = new ThrottledWork[String, GenerateTxResponse] {
          override def work(reason: String): GenerateTxResponse = currentGroup.electrum.makeCPFP(specs, fromOuts.toSet, ourPubKeyScript, rate)
          override def process(reason: String, response: GenerateTxResponse): Unit = update(response.fee.toMilliSatoshi.asSome, showIssue = false)
          override def error(exc: Throwable): Unit = update(feeOpt = None, showIssue = true)
        }

        override def update(feeOpt: Option[MilliSatoshi], showIssue: Boolean): Unit = UITask {
          val currentAmount = CoinDenom.directedTT(incoming = receivedMsat, outgoing = 0L.msat, cardOut, cardIn, cardZero, isIncoming = true)
          val afterAmount = CoinDenom.directedTT(feeOpt.map(receivedMsat.-).getOrElse(receivedMsat), 0L.msat, cardOut, cardIn, cardZero, isIncoming = true)
          sendView.cpfpView.cpfpCurrent.secondItem.setText(currentAmount.html)
          sendView.cpfpView.cpfpAfter.secondItem.setText(afterAmount.html)
          updatePosButton(alert, feeOpt.isDefined).run
          super.update(feeOpt, showIssue)
        }.run
      }

      def attempt(alert: AlertDialog): Unit = {
        // Transaction could have gotten a confirmation while user was filling a form
        val sanityCheck = currentGroup.electrum.doubleSpent(specs.head.data.keys.ewt.xPub, info.tx)
        if (sanityCheck.depth > 0 || sanityCheck.isDoubleSpent) return

        val cpfpBumpOrder = SemanticOrder(info.txid.toHex, System.currentTimeMillis)
        // Only update parent semantic order if it does not already have one, record it BEFORE sending CPFP
        val parentDescWithOrder = info.description.withNewOrderCond(cpfpBumpOrder.copy(order = Long.MinValue).asSome)
        currentGroup.txDataBag.updDescription(parentDescWithOrder, info.txid)

        runInFutureProcessOnUI(currentGroup.electrum.makeCPFP(specs, fromOuts.toSet, ourPubKeyScript, feeView.rate), onFail) { response =>
          val desc = CoinDescription(accountAddress :: Nil, label = None, currentGroup.netId, cpfpBumpOrder.asSome, cpfpBy = None, cpfpOf = info.txid.asSome)
          alert.dismiss

          runFutureProcessOnUI(broadcast(currentGroup, desc, response.tx, response.transferred, sent = Satoshi(0L), response.fee, incoming = 1), onFail) {
            case None => currentGroup.txDataBag.updDescription(parentDescWithOrder.withNewCPFPBy(response.tx.txid), info.txid)
            case Some(error) => cleanFailedBtcBroadcast(currentGroup, info, response.tx.txid.toHex, error.message)
          }
        }
      }

      lazy val alert = {
        val builder = titleBodyAsViewBuilder(getString(cpfp_explain).asDefView, sendView.body)
        mkCheckForm(attempt, none, builder, dialog_ok, dialog_cancel)
      }

      feeView.update(feeOpt = None, showIssue = false)
      feeView.fvc.customFeerateOption.performClick
      sendView.defaultView = sendView.cpfpView
      sendView.switchToDefault(alert)
    }

    def boostRBF(info: CoinDetails): Unit = info.extPubs.flatMap(currentGroup.electrum.specs.get) match {
      case specs if specs.size < info.extPubs.size => WalletApp.app.quickToast(error_no_wallet)
      case specs if info.description.taRoi.isDefined => doBoostRBF(specs, info, txSendProxyTa)
      case specs => doBoostRBF(specs, info, txToSendProxyNoop)
    }

    def doBoostRBF(specs: Seq[WalletSpec], info: CoinDetails, txToSendProxy: TxToSendProxy): Unit = {
      val currentFee = CoinDenom.parsedTT(info.feeSat.toMilliSatoshi, cardIn, cardZero)
      val changeTo = ElectrumWallet.orderByImportance(candidates = specs).head

      val sendView = new BtcSendView(currentGroup, specs, MAX_MSAT)
      val blockTarget = currentGroup.feeRates.info.onChainFeeConf.feeTargets.fundingBlockTarget
      val target = currentGroup.feeRates.info.onChainFeeConf.feeEstimator.getFeeratePerKw(blockTarget)
      lazy val feeView = new FeeView[RBFResponse](currentGroup.fiatRates, FeeratePerByte(target), sendView.rbfView.fvc) {
        rate = target

        worker = new ThrottledWork[String, RBFResponse] {
          override def process(reason: String, response: RBFResponse): Unit = response.result match {
            case Left(ElectrumWallet.PARENTS_MISSING) => showRbfErrorDesc(rbf_err_parents_missing)
            case Left(ElectrumWallet.FOREIGN_INPUTS) => showRbfErrorDesc(rbf_err_foreign_inputs)
            case Right(res) => update(res.fee.toMilliSatoshi.asSome, showIssue = false)
            case _ => error(new RuntimeException)
          }

          override def work(reason: String): RBFResponse = currentGroup.electrum.rbfBump(specs, changeTo, info.tx, rate)
          override def error(exc: Throwable): Unit = update(feeOpt = None, showIssue = true)
        }

        private def showRbfErrorDesc(descRes: Int): Unit = UITask {
          super.update(feeOpt = Option.empty, showIssue = false)
          setVis(isVisible = true, sendView.rbfView.rbfIssue)
          updatePosButton(alert, isEnabled = false).run
          sendView.rbfView.rbfIssue.setText(descRes)
        }.run

        override def update(feeOpt: Option[MilliSatoshi], showIssue: Boolean): Unit = UITask {
          updatePosButton(alert, isEnabled = feeOpt.isDefined).run
          setVis(isVisible = false, sendView.rbfView.rbfIssue)
          super.update(feeOpt, showIssue)
        }.run
      }

      def attempt(alert1: AlertDialog): Unit = {
        // Transaction could have gotten a confirmation while user was filling a form
        val sanityCheck = currentGroup.electrum.doubleSpent(specs.head.data.keys.ewt.xPub, info.tx)
        if (sanityCheck.depth > 0 || sanityCheck.isDoubleSpent) return

        val rbfParams = RBFParams(info.description.rbf.map(_.ofTxid).getOrElse(info.txid), CoinDescription.RBF_BOOST)
        val rbfBumpOrder = SemanticOrder(id = rbfParams.ofTxid.toHex, order = -System.currentTimeMillis)

        def proceedBroadcastWithoutConfirm(response: GenerateTxResponse): Unit = runAnd(alert1.dismiss) {
          // When all funds were sent a higher fee is deduced from receiver, so sent amount would get smaller
          val sentAmount = response match { case _: SendAllResponse => response.transferred case _ => info.sentSat }
          val desc = CoinDescription(Nil, None, currentGroup.netId, rbfBumpOrder.asSome, None, None, rbfParams.asSome, info.description.taRoi)
          runFutureProcessOnUI(broadcast(currentGroup, desc, response.tx, received = Satoshi(0L), sentAmount, response.fee, incoming = 0), onFail) {
            case None => currentGroup.txDataBag.updDescription(info.description.withNewOrderCond(rbfBumpOrder.copy(order = Long.MaxValue).asSome), info.txid)
            case Some(error) => cleanFailedBtcBroadcast(currentGroup, info, response.tx.txid.toHex, error.message)
          }
        }

        sendView.setInputEnabled(alert1, isEnabled = false).run
        val proceed: ResponseToNothing = txToSendProxy(proceedBroadcastWithoutConfirm, sendView, alert1)
        runInFutureProcessOnUI(currentGroup.electrum.rbfBump(specs, changeTo, info.tx, feeView.rate).result.right.get, onFail)(proceed)
      }

      lazy val alert = {
        val builder = titleBodyAsViewBuilder(getString(rbf_boost_explain).asDefView, sendView.body)
        mkCheckForm(attempt, none, builder, dialog_ok, dialog_cancel)
      }

      sendView.rbfView.rbfCurrent.secondItem.setText(currentFee.html)
      feeView.update(feeOpt = Option.empty, showIssue = false)
      feeView.fvc.customFeerateOption.performClick
      sendView.defaultView = sendView.rbfView
      sendView.switchToDefault(alert)
    }

    def cancelRBF(info: CoinDetails): Unit = info.extPubs.flatMap(currentGroup.electrum.specs.get) match {
      case Nil => WalletApp.app.quickToast(error_no_wallet) case specs => doCancelRBF(specs, info)
    }

    def doCancelRBF(specs: Seq[WalletSpec], info: CoinDetails): Unit = {
      val (ourPubKeyScript, accountAddress) = randAccountKeyAddress(specs)

      val sendView = new BtcSendView(currentGroup, specs, MAX_MSAT)
      val currentFee = CoinDenom.parsedTT(info.feeSat.toMilliSatoshi, cardIn, cardZero)
      val blockTarget = currentGroup.feeRates.info.onChainFeeConf.feeTargets.fundingBlockTarget
      val target = currentGroup.feeRates.info.onChainFeeConf.feeEstimator.getFeeratePerKw(blockTarget)
      lazy val feeView = new FeeView[RBFResponse](currentGroup.fiatRates, FeeratePerByte(target), sendView.rbfView.fvc) {
        rate = target

        worker = new ThrottledWork[String, RBFResponse] {
          override def process(reason: String, response: RBFResponse): Unit = response.result match {
            case Left(ElectrumWallet.PARENTS_MISSING) => showRbfErrorDesc(rbf_err_parents_missing)
            case Left(ElectrumWallet.FOREIGN_INPUTS) => showRbfErrorDesc(rbf_err_foreign_inputs)
            case Right(res) => update(res.fee.toMilliSatoshi.asSome, showIssue = false)
            case _ => error(new RuntimeException)
          }

          override def work(reason: String): RBFResponse = currentGroup.electrum.rbfReroute(specs, info.tx, rate, ourPubKeyScript)
          override def error(exception: Throwable): Unit = update(feeOpt = None, showIssue = true)
        }

        private def showRbfErrorDesc(descRes: Int): Unit = UITask {
          super.update(feeOpt = Option.empty, showIssue = false)
          setVis(isVisible = true, sendView.rbfView.rbfIssue)
          updatePosButton(alert, isEnabled = false).run
          sendView.rbfView.rbfIssue.setText(descRes)
        }.run

        override def update(feeOpt: Option[MilliSatoshi], showIssue: Boolean): Unit = UITask {
          updatePosButton(alert, isEnabled = feeOpt.isDefined).run
          setVis(isVisible = false, sendView.rbfView.rbfIssue)
          super.update(feeOpt, showIssue)
        }.run
      }

      def attempt(alert: AlertDialog): Unit = {
        // Transaction could have gotten a confirmation while user was filling a form
        val sanityCheck = currentGroup.electrum.doubleSpent(specs.head.data.keys.ewt.xPub, info.tx)
        if (sanityCheck.depth > 0 || sanityCheck.isDoubleSpent) return

        val rbfParams = RBFParams(info.description.rbf.map(_.ofTxid).getOrElse(info.txid), CoinDescription.RBF_CANCEL)
        val rbfBumpOrder = SemanticOrder(id = rbfParams.ofTxid.toHex, order = -System.currentTimeMillis)

        runInFutureProcessOnUI(currentGroup.electrum.rbfReroute(specs, info.tx, feeView.rate, ourPubKeyScript).result.right.get, onFail) { response =>
          val desc = CoinDescription(accountAddress :: Nil, label = None, currentGroup.netId, rbfBumpOrder.asSome, cpfpBy = None, cpfpOf = None, rbfParams.asSome)
          alert.dismiss

          // This spends the same inputs, so we get back everything a canceled tx took (sent amount and its fee) minus a new fee
          runFutureProcessOnUI(broadcast(currentGroup, desc, response.tx, info.sentSat + info.feeSat - response.fee, sent = 0L.sat, response.fee, incoming = 1), onFail) {
            case None => currentGroup.txDataBag.updDescription(info.description.withNewOrderCond(rbfBumpOrder.copy(order = Long.MaxValue).asSome), info.txid)
            case Some(error) => cleanFailedBtcBroadcast(currentGroup, info, response.tx.txid.toHex, error.message)
          }
        }
      }

      lazy val alert = {
        val title = getString(rbf_cancel_explain).asDefView
        val builder = titleBodyAsViewBuilder(title, sendView.body)
        mkCheckForm(attempt, none, builder, dialog_ok, dialog_cancel)
      }

      sendView.rbfView.rbfCurrent.secondItem.setText(currentFee.html)
      feeView.update(feeOpt = Option.empty, showIssue = false)
      feeView.fvc.customFeerateOption.performClick
      sendView.defaultView = sendView.rbfView
      sendView.switchToDefault(alert)
    }

    // VIEW RELATED

    def collapse: Unit = {
      openListItems -= currentDetails.identity
      setVis(isVisible = false, extraInfo)
      extraInfo.removeAllViewsInLayout
    }

    def expand: Unit = {
      openListItems += currentDetails.identity
      setVis(isVisible = true, extraInfo)
      extraInfo.removeAllViewsInLayout

      currentDetails match {
        case info: CoinDetails =>
          val isRbfCancel = info.description.rbf.exists(_.mode == CoinDescription.RBF_CANCEL)
          val canRBF = !info.isIncoming && !info.isDoubleSpent && !info.isConfirmed && info.description.cpfpOf.isEmpty
          val canCPFP = info.isIncoming && !info.isDoubleSpent && !info.isConfirmed && info.description.rbf.isEmpty && info.description.canBeCPFPd
          val fee = CoinDenom.parsed(info.feeSat.toMilliSatoshi, cardIn, cardZero)

          for (label <- info.description.label) addFlowChip(extraInfo, label, R.drawable.border_white, None)
          addFlowChip(extraInfo, getString(popup_txid).format(info.identity.short), R.drawable.border_gray)(me browse currentGroup.explorer + info.identity)
          if (!info.isIncoming || isRbfCancel || info.description.cpfpOf.isDefined) addFlowChip(extraInfo, getString(popup_fee).format(fee), R.drawable.border_gray)(none)

          if (canRBF) addFlowChip(extraInfo, getString(dialog_boost), R.drawable.border_white)(self boostRBF info)
          if (canRBF) addFlowChip(extraInfo, getString(dialog_cancel), R.drawable.border_white)(self cancelRBF info)
          if (canCPFP) addFlowChip(extraInfo, getString(dialog_boost), R.drawable.border_white)(self boostCPFP info)
      }
    }

    def updateDetails(details: ItemDetails): Unit = {
      currentGroup = details.description.networkId match {
        case WalletApp.ID_BTC => WalletApp.btc
        case WalletApp.ID_ECX => WalletApp.ecx
        case _ => throw new Exception
      }

      currentDetails = details
      if (openListItems contains currentDetails.identity) expand else collapse
      meta setText WalletApp.when(currentDetails.date, WalletApp.app.dateFormat)
      val isEphemeral = WalletApp.pendingInfos.contains(currentDetails.identity)
      itemView.setAlpha { if (isEphemeral) 0.5F else 1F }

      currentDetails match {
        case info: CoinDetails =>
          // Ephemeral tx has no connected wallet while it's being broadcasted
          // User may remove a wallet while related transactions are getting confirmed
          val hasNoWallets = info.extPubs.flatMap(currentGroup.electrum.specs.get).isEmpty
          val isCanceled = info.isDoubleSpent || info.description.cpfpBy.isDefined
          stripe.setIdle(isCanceled || info.isConfirmed || hasNoWallets)

          if (isCanceled) statusIcon.setImageResource(R.drawable.block_24)
          else if (info.isConfirmed) statusIcon.setImageResource(R.drawable.done_24)
          else if (hasNoWallets) statusIcon.setImageResource(R.drawable.question_24)
          else statusIcon.setImageResource(R.drawable.hourglass_empty_24)
      }

      currentDetails match {
        case info: CoinDetails if info.description.cpfpOf.isDefined => setVisibleIcon(R.id.inBoosted)
        case info: CoinDetails if info.description.rbf.exists(_.mode == CoinDescription.RBF_BOOST) => setVisibleIcon(R.id.outBoosted)
        case info: CoinDetails if info.description.rbf.exists(_.mode == CoinDescription.RBF_CANCEL) => setVisibleIcon(R.id.outCancelled)
        case info: CoinDetails if info.description.networkId == WalletApp.ID_BTC => setVisibleIcon(R.id.btcInOut)
        case info: CoinDetails if info.description.networkId == WalletApp.ID_ECX => setVisibleIcon(R.id.ecxInOut)
        case _ => throw new Exception
      }

      currentDetails match {
        case info: CoinDetails if info.description.rbf.exists(_.mode == CoinDescription.RBF_BOOST) => amount.setText(description_rbf_boost)
        case info: CoinDetails => amount.setText(CoinDenom.directedTT(info.receivedSat.toMilliSatoshi, info.sentSat.toMilliSatoshi, cardOut, cardIn, cardZero, info.isIncoming).html)
      }
    }

    def setVisibleIcon(id: Int): Unit = if (lastVisibleIconId != id) {
      iconMap.get(lastVisibleIconId).foreach(_ setVisibility View.GONE)
      iconMap.get(id).foreach(_ setVisibility View.VISIBLE)
      lastVisibleIconId = id
    }
  }

  // LISTENERS

  private var viewUpdateSub = Option.empty[Subscription]
  private var cardsResetSub = Option.empty[Subscription]

  private val chainListener = new WalletEventsListener {
    private def findAndExecute(netId: Int)(fun: CoinWalletCard => Unit) = walletCards.manager.cardViews.collect {
      case netCardView: CoinWalletCard if netCardView.group.netId == netId => UITask(fun apply netCardView).run
    }

    override def onChainMasterSelected(netId: Int, event: InetSocketAddress): Unit = findAndExecute(netId)(_.cardView setAlpha 1F)
    override def onChainDisconnected(netId: Int): Unit = findAndExecute(netId)(_.cardView setAlpha 0.75F)

    override def onChainSyncing(netId: Int, start: Int, now: Int, maxValue: Int): Unit = findAndExecute(netId) { netCardView =>
      setVis(netCardView.progress.getVisibility == View.VISIBLE || maxValue - now > 2016 * 4, netCardView.progress)
      netCardView.progress.setMax(maxValue - start)
      netCardView.progress.setProgress(now - start)
    }

    override def onChainSyncEnded(netId: Int, localTip: Blockchain.BlockIndex): Unit =
      findAndExecute(netId) { netCardView =>
        setVis(isVisible = false, netCardView.progress)
      }

    override def onWalletReady(netId: Int, event: WalletReady): Unit =
      DbStreams.next(DbStreams.txStream)
  }

  private val taErrorListener = new LinkClient.Listener(LinkClient.ALL_IDS) {
    override def onResponse(args: Option[LinkClient.ResponseArguments] = None): Unit = args.foreach {
      case LinkClient.Failure(LinkClient.ACCOUNT_BANNED) => extendedWarn(msgRes = ta_account_disabled).run
      case fail: LinkClient.Failure => UITask(WalletApp.app quickToast fail.failureCode.toString).run
      case _ => // Not interested in anything else
    }

    def extendedWarn(msgRes: Int) = UITask {
      val title = new TitleView(me getString msgRes).asDefView
      val bld = titleBodyAsViewBuilder(null, title).setPositiveButton(dialog_ok, null)
      showForm(bld.create)
    }
  }

  private val fiatListener = new FiatRatesListener {
    def onFiatRates(rates: FiatRatesInfo): Unit =
      UITask(walletCards.updateView).run
  }

  // Lifecycle methods

  override def onNewIntent(intent: Intent): Unit = {
    super.onNewIntent(intent)
    setIntent(intent)
  }

  override def onResume: Unit = runAnd(super.onResume) {
    val dataOpt = Seq(getIntent.getDataString, getIntent getStringExtra Intent.EXTRA_TEXT).find(externalData => null != externalData)
    runInFutureProcessOnUI(dataOpt foreach InputParser.recordValue, none)(_ => try checkExternalData(noneRunnable) catch none)
    setIntent(new Intent)
  }

  override def onDestroy: Unit = {
    try WalletApp.linkClient ! LinkClient.CmdRemove(taErrorListener) catch none
    try WalletApp.btc.electrum.catcher ! WalletEventsCatcher.Remove(chainListener) catch none
    try WalletApp.ecx.electrum.catcher ! WalletEventsCatcher.Remove(chainListener) catch none
    try WalletApp.btc.fiatRates.listeners -= fiatListener catch none
    try WalletApp.ecx.fiatRates.listeners -= fiatListener catch none
    viewUpdateSub.foreach(_.unsubscribe)
    cardsResetSub.foreach(_.unsubscribe)
    super.onDestroy
  }

  override def onRequestPermissionsResult(reqCode: Int, permissions: Array[String], results: Array[Int] = Array.empty): Unit =
    if (reqCode == scannerRequestCode && results.nonEmpty) results.head match {
      case PackageManager.PERMISSION_DENIED if !ActivityCompat.shouldShowRequestPermissionRationale(me, android.Manifest.permission.CAMERA) =>
        val intent = new Intent(android.provider.Settings.ACTION_APPLICATION_DETAILS_SETTINGS, Uri parse s"package:$getPackageName").addFlags(Intent.FLAG_ACTIVITY_NEW_TASK)
        mkCheckForm(alert => runAnd(alert.dismiss)(me startActivity intent), none, titleBodyAsViewBuilder(getString(error_camera_denied).asDefView, null), dialog_ok, dialog_cancel)
      case PackageManager.PERMISSION_DENIED => WalletApp.app.quickToast(error_camera_declined)
      case PackageManager.PERMISSION_GRANTED => bringScanner(null)
    }

  override def checkExternalData(whenNone: Runnable): Unit = {
    def chooseTargetNetwork(addresses: Seq[String] = Nil)(proceed: NetworkWalletGroup => Unit): Unit = {
      val activeGroups = List(WalletApp.btc, WalletApp.ecx).filter(_.electrum.specs.nonEmpty)

      activeGroups match {
        case group :: Nil => proceed(group)
        case Nil => WalletApp.app.quickToast(error_no_wallet)
        case _ => bringNetworkSelector(addresses)(proceed)
      }
    }

    InputParser.checkAndMaybeErase {
      case a2a: MultiAddressParser.AddressToAmount if a2a.ok(WalletApp.btc.electrum) =>
        chooseTargetNetwork(a2a.values.firstItems.toList) { group =>
          bringMultiAddressSend(group, a2a)
        }

      case cu: PlainCoinUri if cu.ok(WalletApp.btc.electrum) =>
        if (cu.prefix.toLowerCase == WalletApp.btc.prefix) bringAddressSend(WalletApp.btc, cu, plainTitle(WalletApp.btc), txToSendProxyNoop).run
        else if (cu.prefix.toLowerCase == WalletApp.ecx.prefix) bringAddressSend(WalletApp.ecx, cu, plainTitle(WalletApp.ecx), txToSendProxyNoop).run
        else chooseTargetNetwork(addresses = cu.address :: Nil) { group => bringAddressSend(group, cu, plainTitle(group), txToSendProxyNoop).run }

      case _ => whenNone.run
    }
  }

  def isSettingsOn: Boolean = walletCards.settingsContainer.getVisibility == View.VISIBLE

  override def START(state: Bundle): Unit =
    WalletApp.isAlive match {
      case true if WalletApp.isOperational =>
        setContentView(R.layout.activity_main)
        WalletApp.btc.electrum.catcher ! chainListener
        WalletApp.ecx.electrum.catcher ! chainListener
        WalletApp.btc.fiatRates.listeners += fiatListener
        WalletApp.ecx.fiatRates.listeners += fiatListener
        WalletApp.linkClient ! taErrorListener

        itemsList.addHeaderView(walletCards.view)
        itemsList.addFooterView(expandContainer)
        itemsList.setAdapter(paymentsAdapter)
        itemsList.setDividerHeight(0)
        itemsList.setDivider(null)

        expand setOnClickListener onButtonTap {
          displayFullIxInfoHistory = !displayFullIxInfoHistory
          expand setRotation { if (displayFullIxInfoHistory) 180F else 0F }
          androidx.transition.TransitionManager.beginDelayedTransition(contentWindow)
          runAnd(loadRecent)(paymentAdapterDataChanged.run)
        }

        walletCards.resetCards
        runAnd(loadRecent)(paymentAdapterDataChanged.run)
        viewUpdateSub = Rx.uniqueFirstAndLastWithinWindow(DbStreams.txStream, 500.millis) {
          // Full view update when it makes sense to load new infos from db (info added, broadcasted, description changed)
          // For BTC txs specifically, we also leverage this opportunity to check whether they got confirmed or double-spent
          loadRecent

          WalletApp.btc.checkConfirms(btcInfosToConsider)
          WalletApp.ecx.checkConfirms(ecxInfosToConsider)
          UITask(walletCards.updateView).run
          paymentAdapterDataChanged.run
        }.asSome

        cardsResetSub = Rx.uniqueFirstAndLastWithinWindow(DbStreams.walletStream, 500.millis) {
          // Full wallet cards reset when it makes sense to reload them from db
          UITask(walletCards.resetCards).run
        }.asSome

      case true =>
        WalletApp.btc.extDataBag.tryGetSecret match {
          case Failure(_: android.database.CursorIndexOutOfBoundsException) =>
            // Record is not present at all, this is probaby a fresh wallet
            me exitTo classOf[SetupActivity]

          case Failure(reason) =>
            // Notify user about it
            throw reason

          case Success(secret) =>
            WalletApp.makeOperational(secret)
            WalletApp.initWallets
            START(state)
        }

      case false =>
        WalletApp.btc.makeAlive(WalletApp.app, lockTime = 0)
        // nLockTime = 499999998 (LOCKTIME_THRESHOLD - 2) is replay-protected
        WalletApp.ecx.makeAlive(WalletApp.app, lockTime = LockTimeThreshold - 2)
        START(state)
    }

  // VIEW HANDLERS

  def bringPasteAddressDialog: Unit = {
    def doBringPasteAddressDialog: Unit = {
      val (builder, extraInputLayout, extraInput) = singleInputPopupBuilder(title = null)
      mkCheckForm(alert => runAnd(alert.dismiss)(proceed), none, builder, dialog_ok, dialog_cancel)
      extraInputLayout.setHint(typing_hints)

      def proceed: Unit = runInFutureProcessOnUI(InputParser recordValue extraInput.getText.toString, onFail) { _ =>
        def attemptProcessInput: Unit = runAnd(doBringPasteAddressDialog)(nothingUsefulTask.run)
        me checkExternalData UITask(attemptProcessInput)
      }
    }

    doBringPasteAddressDialog
  }

  def bringScanner(view: View): Unit = {
    def onCreated(sheet: sheets.OnceBottomSheet) = {
      sheet.altAction setOnClickListener onButtonTap {
        timer.schedule(UITask(bringPasteAddressDialog), 225)
        sheet.dismiss
      }

      setVisMany(true -> sheet.instruction, true -> sheet.altAction)
      sheet.instruction.setText(typing_hints)
      sheet.altAction.setText(dialog_paste)
    }

    val onScan = UITask(me checkExternalData nothingUsefulTask)
    val sheet = new sheets.OnceBottomSheet(me, onCreated, onScan)
    callScanner(sheet)
  }

  def toggleSettingsMode(view: View): Unit = {
    androidx.transition.TransitionManager.beginDelayedTransition(walletCards.view)
    setVis(!isSettingsOn, walletCards.settingsContainer)
    walletCards.updateView
  }

  def plainTitle(group: NetworkWalletGroup)(uri: PlainCoinUri): TitleView = {
    val label = uri.label.map(label => s"<br><br><b>$label</b>").getOrElse(new String)
    val caption = getString(dialog_send).format(group.ticker, uri.address.short, label)
    new TitleView(caption)
  }

  def bringNetworkSelector(addresses: Seq[String] = Nil)(proceed: NetworkWalletGroup => Unit): Unit = {
    val questionRes = if (addresses.size == 1) network_selector_question_single else network_selector_question_multiple

    val body = getLayoutInflater.inflate(R.layout.frag_network_selector, null)
    val addressList = body.findViewById(R.id.networkAddresses).asInstanceOf[LinearLayout]
    val question = body.findViewById(R.id.networkQuestion).asInstanceOf[TextView]
    question setText questionRes

    def addAddress(text: CharSequence): Unit = {
      val item = new TwoSidedItem(getLayoutInflater.inflate(R.layout.frag_two_sided_item_gen, addressList, false), text, new String)
      val addressParams = item.firstItem.getLayoutParams.asInstanceOf[RelativeLayout.LayoutParams]
      addressParams.addRule(RelativeLayout.CENTER_IN_PARENT)
      item.firstItem.setLayoutParams(addressParams)
      addressList.addView(item.parent)
    }

    for (address <- addresses take 3)
      addAddress(address.long.html)

    if (addresses.size > 3) {
      val msg = getResources getStringArray R.array.network_selector_more
      val moreText = WalletApp.app.plurOrZero(msg, addresses.size - 3)
      addAddress(moreText)
    }

    val builder = titleBodyAsViewBuilder(getString(network_selector_title).asDefView, body)
    lazy val alert = mkCheckForm(_ => none, none, builder, -1, dialog_cancel)

    def button(buttonRes: Int, group: NetworkWalletGroup): Unit = {
      val networkButton = body.findViewById(buttonRes).asInstanceOf[View]
      val name = networkButton.findViewById(R.id.networkButtonName).asInstanceOf[TextView]
      networkButton.findViewById(R.id.networkButtonBackground).asInstanceOf[View] setBackgroundResource group.bgRes
      networkButton.findViewById(R.id.networkButtonTicker).asInstanceOf[TextView] setText group.ticker
      name setTextColor android.graphics.Color.parseColor(group.zeroColor)
      name setText group.coinName

      networkButton setOnClickListener onButtonTap {
        runAnd(alert.dismiss)(proceed apply group)
      }
    }

    button(R.id.ecxNetworkButton, WalletApp.ecx)
    button(R.id.btcNetworkButton, WalletApp.btc)
    alert
  }

  def loanTitle(loan: LinkClient.LoanAd): TitleView = {
    val durationHuman = WalletApp.app.plurOrZero(daysLeftRes, loan.durationDays.toInt)
    val parentDuration = getLayoutInflater.inflate(R.layout.frag_two_sided_item_ta, null)
    val parentAPR = getLayoutInflater.inflate(R.layout.frag_two_sided_item_ta, null)

    val titleView = new TitleView(s"<b>${me getString ta_loan} ${WalletApp.btc.ticker}</b>")
    titleView.view.addView(new TwoSidedItem(parentDuration, getString(ta_loan_duration), durationHuman).parent)
    titleView.view.addView(new TwoSidedItem(parentAPR, getString(ta_loan_annual_return), Denomination.formatRoi format loan.roi).parent)
    addFlowChip(titleView.flow, "tactical-advantage.trading", R.drawable.border_white)(me browse "https://tactical-advantage.trading")
    titleView
  }

  def proceedConfirm(group: NetworkWalletGroup, sendView: BtcSendView, desc: CoinDescription, alert: AlertDialog, response: GenerateTxResponse): Unit = {
    sendView.confirmView.confirmFiat.secondItem setText WalletApp.currentMsatInFiatHuman(group.fiatRates, response.transferred.toMilliSatoshi).html
    sendView.confirmView.confirmAmount.secondItem setText CoinDenom.parsedTT(response.transferred.toMilliSatoshi, cardIn, cardZero).html
    sendView.confirmView.confirmFee.secondItem setText CoinDenom.parsedTT(response.fee.toMilliSatoshi, cardIn, cardZero).html
    sendView.confirmView.chainEditButton setOnClickListener onButtonTap(sendView switchToDefault alert)
    sendView.confirmView.chainCancelButton setOnClickListener onButtonTap(alert.dismiss)
    WalletApp.app.hideKeys(sendView.editView.rmc.fiatInputAmount)
    sendView.setButtonsVisible(alert, on = false)
    sendView.switchTo(sendView.confirmView)

    sendView.confirmView.chainNextButton setOnClickListener onButtonTap {
      val broadcastFuture = broadcast(group, desc, response.tx, received = Satoshi(0L), sent = response.transferred, response.fee, incoming = 0)
      runFutureProcessOnUI(broadcastFuture, onFail) { case Some(error) => cleanFailedBroadcast(response.tx.txid.toHex, error.message) case None => }
      alert.dismiss
    }
  }

  def bringAddressSend[T <: CoinUri](group: NetworkWalletGroup, cu: T, makeTitle: T => TitleView, txToSendProxy: TxToSendProxy) = UITask {
    val pubKeyScript = group.electrum.addressToPubKeyScript(cu.address)

    new WalletSelector(makeTitle(cu), group) {
      def onOk(specs: List[WalletSpec] = Nil): Unit = {
        val sendView = new BtcSendView(group, specs, cu.maxAmount)
        val changeTo = ElectrumWallet.orderByImportance(specs).head

        def attempt(alert1: AlertDialog): Unit = {
          sendView.setInputEnabled(alert1, isEnabled = false).run
          val proceed = txToSendProxy(proceedConfirm(group, sendView, cu.desc.copy(networkId = group.netId), alert1, _: GenerateTxResponse), sendView, alert1)
          runInFutureProcessOnUI(group.electrum.makeTx(specs, changeTo, pubKeyScript, sendView.rm.resultMsat.truncateToSatoshi, Map.empty, feeView.rate), onFail)(proceed)
        }

        lazy val alert = {
          val neutralRes = if (cu.amount.isDefined) -1 else dialog_max
          val builder = titleBodyAsViewBuilder(makeTitle(cu).asColoredView(group.bgRes), sendView.body)
          mkCheckFormNeutral(attempt, none, _ => sendView.rm.updateText(sendView.totalCanSend), builder, dialog_ok, dialog_cancel, neutralRes)
        }

        lazy val feeView = new FeeView[GenerateTxResponse](group.fiatRates, FeeratePerByte(1L.sat), sendView.editView.fvc) {
          val mutualCloseBlockTarget = group.feeRates.info.onChainFeeConf.feeTargets.mutualCloseBlockTarget
          rate = group.feeRates.info.onChainFeeConf.feeEstimator.getFeeratePerKw(mutualCloseBlockTarget)

          worker = new ThrottledWork[String, GenerateTxResponse] {
            // This is a generic sending facility which may send to non-segwit, so always use a safer high dust threshold
            override def work(reason: String): GenerateTxResponse = group.electrum.makeTx(specs, changeTo, pubKeyScript, sendView.rm.resultMsat.truncateToSatoshi, Map.empty, rate)
            override def error(exception: Throwable): Unit = update(feeOpt = None, showIssue = sendView.rm.resultMsat >= group.electrum.params.dustLimit)
            override def process(reason: String, response: GenerateTxResponse): Unit = update(response.fee.toMilliSatoshi.asSome, showIssue = false)
          }

          override def update(feeOpt: Option[MilliSatoshi], showIssue: Boolean): Unit = UITask {
            updatePosButton(alert, isEnabled = feeOpt.isDefined).run
            super.update(feeOpt, showIssue)
          }.run
        }

        // Automatically update a candidate transaction each time user changes amount value
        sendView.rm.rmc.inputAmount addTextChangedListener onTextChange(feeView.worker.addWork)
        feeView.update(feeOpt = None, showIssue = false)

        cu.amount.foreach { asked =>
          sendView.rm.updateText(value = asked)
          sendView.rm.rmc.inputAmount.setEnabled(false)
          sendView.rm.rmc.fiatInputAmount.setEnabled(false)
        }
      }
    }
  }

  def bringMultiAddressSend(group: NetworkWalletGroup, a2a: MultiAddressParser.AddressToAmount) = {
    val scriptToAmount = a2a.values.firstItems.map(group.electrum.addressToPubKeyScript).zip(a2a.values.secondItems).toMap
    val titleMsg = getString(dialog_send_many).format(group.ticker)

    new WalletSelector(titleMsg, group) {
      def onOk(specs: List[WalletSpec] = Nil): Unit = {
        val changeTo = ElectrumWallet.orderByImportance(specs).head
        val sendView = new BtcSendView(group, specs, MAX_MSAT)

        def attempt(alert1: AlertDialog): Unit = {
          val desc = CoinDescription(a2a.values.firstItems.toList, None, group.netId)
          val proceed = proceedConfirm(group, sendView, desc, alert1, _: GenerateTxResponse)
          runInFutureProcessOnUI(group.electrum.makeBatchTx(specs, changeTo, scriptToAmount, feeView.rate), onFail)(proceed)
        }

        lazy val alert = {
          val view = new TitleView(titleMsg).asColoredView(group.bgRes)
          mkCheckForm(attempt, none, titleBodyAsViewBuilder(view, sendView.body),
            dialog_ok, dialog_cancel)
        }

        lazy val feeView = new FeeView[GenerateTxResponse](group.fiatRates, FeeratePerByte(1L.sat), sendView.editView.fvc) {
          val mutualCloseBlockTarget = group.feeRates.info.onChainFeeConf.feeTargets.mutualCloseBlockTarget
          rate = group.feeRates.info.onChainFeeConf.feeEstimator.getFeeratePerKw(mutualCloseBlockTarget)

          worker = new ThrottledWork[String, GenerateTxResponse] {
            override def work(reason: String): GenerateTxResponse = group.electrum.makeBatchTx(specs, changeTo, scriptToAmount, rate)
            override def process(reason: String, response: GenerateTxResponse): Unit = update(response.fee.toMilliSatoshi.asSome, showIssue = false)
            override def error(exception: Throwable): Unit = update(feeOpt = None, showIssue = true)
          }

          override def update(feeOpt: Option[MilliSatoshi], showIssue: Boolean): Unit = UITask {
            updatePosButton(alert, isEnabled = feeOpt.isDefined).run
            super.update(feeOpt, showIssue)
          }.run
        }

        for (address \ amount <- a2a.values.reverse) {
          val humanAmount = CoinDenom.parsedTT(amount.toMilliSatoshi, cardIn, cardZero)
          val parent = getLayoutInflater.inflate(R.layout.frag_two_sided_item_gen, null)
          new TwoSidedItem(parent, address.short.html, humanAmount.html)
          sendView.editChain.addView(parent, 0)
        }

        setVis(isVisible = false, sendView.inputChain)
        feeView.update(feeOpt = None, showIssue = false)
        feeView.worker addWork "MULTI-SEND-INIT-CALL"
      }
    }
  }

  def bringTaSignInDialogEmail(titleMsg: String): Unit = {
    val (builder, extraInputLayout, extraInputField) = singleInputPopupBuilder(new TitleView(titleMsg).asDefView)
    lazy val alert = mkCheckForm(proceed, none, builder, dialog_ok, dialog_cancel)

    lazy val listener = new LinkClient.Listener("login-email") {
      override def onDisconnected: Unit = onText(extraInputField.getText.toString)
      override def onResponse(args: Option[LinkClient.ResponseArguments] = None): Unit =
        if (args.isEmpty) moveToPass.run else onDisconnected
    }

    def moveToPass = UITask {
      val email = extraInputField.getText.toString
      timer.schedule(bringTaSignInDialogPass(email), 225)
      alert.dismiss
    }

    def proceed(unused: AlertDialog): Unit = {
      updatePosButton(alert, isEnabled = false).run
      val loginReq = LinkClient.Login(None, extraInputField.getText.toString)
      WalletApp.linkClient ! LinkClient.Request(loginReq, listener.id)
    }

    def onText(inputText: String) = {
      val matcher = Patterns.EMAIL_ADDRESS.matcher(inputText)
      updatePosButton(alert, matcher.matches).run
    }

    WalletApp.linkClient ! listener
    extraInputLayout.setHint(ta_login_email)
    updatePosButton(alert, isEnabled = false).run
    extraInputField addTextChangedListener onTextChange(onText)

    alert setOnDismissListener onDismiss {
      val cmd = LinkClient.CmdRemove(listener)
      WalletApp.linkClient ! cmd
    }
  }

  def bringTaSignInDialogPass(email: String) = UITask {
    val title = new TitleView(me getString ta_login_title_pass).asDefView
    val (builder, extraInputLayout, extraInputField) = singleInputPopupBuilder(title)
    lazy val alert = mkCheckForm(doLogin, none, builder, dialog_ok, dialog_cancel)

    lazy val listener = new LinkClient.Listener(LinkClient.USER_UPDATE) {
      override def onDisconnected: Unit = onText(extraInputField.getText.toString)
      override def onResponse(args: Option[LinkClient.ResponseArguments] = None): Unit = args.foreach {
        case _: LinkClient.Failure => onDisconnected // Something like a wrong password, allow to retry
        case _ => UITask(alert.dismiss).run // State update has already been handled, nothing to do
      }
    }

    def doLogin(unused: AlertDialog): Unit = {
      updatePosButton(alert, isEnabled = false).run
      val loginReq = LinkClient.Login(Some(extraInputField.getText.toString), email)
      WalletApp.linkClient ! LinkClient.Request(loginReq, listener.id)
    }

    def onText(inputText: String) =
      updatePosButton(alert, inputText.nonEmpty).run

    WalletApp.linkClient ! listener
    extraInputLayout.setHint(ta_login_pass)
    updatePosButton(alert, isEnabled = false).run
    extraInputField addTextChangedListener onTextChange(onText)

    alert setOnDismissListener onDismiss {
      val cmd = LinkClient.CmdRemove(listener)
      WalletApp.linkClient ! cmd
    }
  }

  def paymentAdapterDataChanged: TimerTask = UITask {
    val identities = (btcInfosToConsider ++ ecxInfosToConsider).map(info => info.description.semanticOrder.map(_.id) getOrElse info.identity)
    setVisMany(allInfos.nonEmpty -> walletCards.recentActivity, (identities.toSet.size > DEFAULT_SHOW_ITEMS) -> expandContainer)
    paymentsAdapter.notifyDataSetChanged
  }

  def broadcast(group: NetworkWalletGroup, desc: CoinDescription, finalTx: Transaction, received: Satoshi, sent: Satoshi, fee: Satoshi, incoming: Int): Future[OkOrError] = {
    val info = CoinDetails(finalTx.toString, finalTx.txid.toHex, invalidPubKey.toString, depth = 0L, received, sent, fee, seenAt = System.currentTimeMillis,
      updatedAt = System.currentTimeMillis, desc, 0L.msat, group.fiatRates.info.rates.toJson.compactPrint, incoming, doubleSpent = 0L)
    WalletApp.pendingInfos(info.identity) = info
    WalletApp.seenInfos(info.identity) = info
    DbStreams.next(DbStreams.txStream)
    group.electrum.broadcast(finalTx)
  }

  def cleanFailedBtcBroadcast(group: NetworkWalletGroup, info: CoinDetails, failedKey: String, message: String): Unit = {
    group.txDataBag.updDescription(info.description, info.txid)
    cleanFailedBroadcast(failedKey, message)
  }

  def cleanFailedBroadcast(failedKey: String, message: String): Unit = {
    WalletApp.pendingInfos.remove(failedKey)
    WalletApp.seenInfos.remove(failedKey)
    DbStreams.next(DbStreams.txStream)
    onFail(message)
  }

  // WALLET CARDS

  abstract class WalletSelector(title: TitleView, group: NetworkWalletGroup) { self =>
    val spendable = group.electrum.specs.values.filter(_.spendable).toList
    val usable = group.electrum.specs.values.filter(_.usable).toList
    def onOk(specs: List[WalletSpec] = Nil): Unit

    if (group.electrum.specs.isEmpty) WalletApp.app.quickToast(error_no_wallet)
    else if (spendable.size == 1) onOk(specs = spendable)
    else if (usable.size == 1) onOk(specs = usable)
    else {
      val info = addFlowChip(title.flow, getString(select_wallets), R.drawable.border_white, None)
      val cardsContainer = getLayoutInflater.inflate(R.layout.frag_linear_layout, null).asInstanceOf[LinearLayout]
      lazy val alert = mkCheckForm(proceed, none, titleBodyAsViewBuilder(title.view, cardsContainer), dialog_ok, dialog_cancel)

      def proceed(alert1: AlertDialog): Unit = runAnd(alert1.dismiss)(self onOk chosenSpecs.toList)
      def chosenSpecs: Seq[WalletSpec] = cards.filter(_.isSelected).map(_.xPub).flatMap(group.electrum.specs.get)

      lazy val cards =
        for (spec <- spendable) yield new CoinWalletCard(spec.data.keys.ewt.xPub, group) {
          setVisMany(false -> cardButtons, false -> infoWalletNotice)

          def onTap: Unit = {
            isSelected = !isSelected
            val totalCanSend = chosenSpecs.map(_.info.lastBalance).sum.toMilliSatoshi
            val formatted = "<b>sum</b> " + CoinDenom.parsedTT(totalCanSend, cardIn, cardZero)
            if (totalCanSend > 0L.msat) info.setText(formatted.html) else info.setText(select_wallets)
            updatePosButton(alert, isEnabled = chosenSpecs.nonEmpty).run
            updateView
          }
        }

      updatePosButton(alert, isEnabled = false).run
      val chooser = new WalletCardManager(cardsContainer)
      chooser.init(cards).cardViews.foreach(_.updateView)
      chooser.unPad
    }
  }

  class WalletCardManager(holder: LinearLayout) {
    var cardViews = List.empty[WalletCard]

    def init(cards: List[WalletCard] = Nil): WalletCardManager = {
      cards.foreach(holder addView _.cardWrap)
      cardViews = cards
      this
    }

    def unPad: Unit = cardViews.foreach { card =>
      val padding: Int = card.cardWrap.getPaddingTop
      card.cardWrap.setPadding(padding, padding, padding, 0)
    }
  }

  abstract class WalletCard {
    val cardWrap: LinearLayout = getLayoutInflater.inflate(R.layout.frag_wallet_card, null).asInstanceOf[LinearLayout]
    val addedItems: LinearLayout = cardWrap.findViewById(R.id.addedItems).asInstanceOf[LinearLayout]
    val progress: ProgressBar = cardWrap.findViewById(R.id.progress).asInstanceOf[ProgressBar]
    val imageTip: ImageView = cardWrap.findViewById(R.id.imageTip).asInstanceOf[ImageView]
    val cardView: CardView = cardWrap.findViewById(R.id.cardView).asInstanceOf[CardView]
    cardView setOnClickListener onButtonTap(onTap)

    val infoContainer: View = cardWrap.findViewById(R.id.infoContainer).asInstanceOf[View]
    val infoWalletLabel: TextView = cardWrap.findViewById(R.id.infoWalletLabel).asInstanceOf[TextView]
    val infoWalletNotice: TextView = cardWrap.findViewById(R.id.infoWalletNotice).asInstanceOf[TextView]
    infoWalletNotice setText tap_to_receive

    val balanceContainer: LinearLayout = cardWrap.findViewById(R.id.balanceContainer).asInstanceOf[LinearLayout]
    val balanceWalletFiat: TextView = cardWrap.findViewById(R.id.balanceWalletFiat).asInstanceOf[TextView]
    val balanceWallet: TextView = cardWrap.findViewById(R.id.balanceWallet).asInstanceOf[TextView]
    val cardButtons: FlowLayout = cardWrap.findViewById(R.id.cardButtons).asInstanceOf[FlowLayout]
    addFlowChip(cardButtons, getString(dialog_hide), R.drawable.border_white)(hide)

    def hide: Unit = none
    def updateView: Unit
    def onTap: Unit
  }

  abstract class CoinWalletCard(val xPub: ExtendedPublicKey, val group: NetworkWalletGroup) extends WalletCard {
    imageTip setImageResource R.drawable.add_24
    var isSelected: Boolean = false

    def updateView: Unit = {
      val spec = group.electrum.specs(xPub)
      val hasMoney = spec.info.lastBalance.toLong > 0L
      val bgResource = if (isSelected) group.bgSelectedRes else group.bgRes
      val nonNative = spec.info.core.attachedMaster.isDefined || spec.info.core.walletType != ElectrumWallet.BIP84
      val label = if (nonNative) s"<i>${spec.info.core.walletType}</i>" else s"${group.coinName}"

      infoWalletLabel setText s"${group.ticker} <font color=${group.zeroColor}>$label</font> ".html
      balanceWallet setText CoinDenom.parsedTT(spec.info.lastBalance.toMilliSatoshi, mainColor = "#FFFFFF", group.zeroColor).html
      balanceWalletFiat setText WalletApp.currentMsatInFiatHuman(group.fiatRates, spec.info.lastBalance.toMilliSatoshi)
      setVisMany(hasMoney -> balanceContainer, !hasMoney -> imageTip)
      infoContainer setBackgroundResource bgResource
    }
  }

  abstract class TaWalletCard(parent: WalletCardsViewHolder) extends WalletCard {
    val usdtClientAccount = new ExpandedEarnAccount(TokenDenom, R.drawable.ic_logo_tether_24)
    val btcClientAccount = new ExpandedEarnAccount(CoinDenom, R.drawable.ic_logo_bitcoin_24)
    addedItems.addView(usdtClientAccount.wrap, 0)
    addedItems.addView(btcClientAccount.wrap, 1)
    infoWalletLabel setText ta_earn_label

    def updateView: Unit =
      WalletApp.linkClient.data match {
        case status: LinkClient.UserStatus =>
          imageTip.setImageResource(R.drawable.info_24)
          val allLoanExps = status.assets.flatMap(_.activeLoans).map(_.daysLeft)
          balanceWallet setText WalletApp.app.plurOrZero(number = allLoanExps.size, opts = activeLoansRes)
          balanceWalletFiat setText WalletApp.app.plurOrZero(number = minOptionByValue(allLoanExps)(_.toInt, 0), opts = daysLeftRes)
          setVisMany(allLoanExps.nonEmpty -> balanceContainer, allLoanExps.isEmpty -> imageTip)
          setVis(isVisible = parent.isEarnAccountExpanded, usdtClientAccount.wrap)
          setVis(isVisible = parent.isEarnAccountExpanded, btcClientAccount.wrap)
          setVis(isVisible = !parent.isEarnAccountExpanded, infoContainer)

          infoWalletNotice setText status.email
          for (stat <- status.assets if stat.asset == USDT) {
            usdtClientAccount.updateStatus(stat, infoWalletNotice)
            usdtClientAccount.updateView(stat, showTaExtended = false)
          }

          for (stat <- status.assets if stat.asset == BTC) {
            btcClientAccount.updateStatus(stat, infoWalletNotice)
            btcClientAccount.updateView(stat, showTaExtended = true)
          }

        case LinkClient.LoggedOut if parent.isEarnAccountExpanded =>
          setVis(isVisible = false, usdtClientAccount.wrap)
          setVis(isVisible = false, btcClientAccount.wrap)
          setVis(isVisible = true, infoContainer)
          parent.isEarnAccountExpanded = false
          updateView
        case LinkClient.LoggedOut =>
          infoWalletNotice setText ta_client_login
          imageTip setImageResource R.drawable.lock_24
          setVis(isVisible = false, balanceContainer)
          setVis(isVisible = true, imageTip)
      }
  }

  class ButtonCall[T <: LinkClient.ResponseArguments : ClassTag](id: String, onOk: T => Unit, button: TextView) extends LinkClient.Listener(id) {
    override def onResponse(args: Option[LinkClient.ResponseArguments] = None): Unit = {
      args.collectFirst { case responseArgs: T => onOk apply responseArgs }
      onDisconnected
    }

    override def onDisconnected: Unit = {
      updateViewEnabled(button, isEnabled = true).run
      WalletApp.linkClient ! LinkClient.CmdRemove(this)
    }

    def send(args: LinkClient.RequestArguments) = {
      updateViewEnabled(button, isEnabled = false).run
      WalletApp.linkClient ! LinkClient.Request(args, id)
      WalletApp.linkClient ! this
    }
  }

  class ExpandedEarnAccount(denom: Denomination, logo: Int) {
    val wrap: LinearLayout = getLayoutInflater.inflate(R.layout.frag_ta_account, null).asInstanceOf[LinearLayout]
    val taBalancesContainer: LinearLayout = wrap.findViewById(R.id.taBalancesContainer).asInstanceOf[LinearLayout]
    val taLoansContainer: LinearLayout = wrap.findViewById(R.id.taLoansContainer).asInstanceOf[LinearLayout]
    val taExtended: FlowLayout = wrap.findViewById(R.id.taExtended).asInstanceOf[FlowLayout]
    val taLoansTitle: View = wrap.findViewById(R.id.taLoansTitle).asInstanceOf[View]
    val taInfo: TextView = wrap.findViewById(R.id.taInfo).asInstanceOf[TextView]

    def updateStatus(status: LinkClient.AssetStatus, view: TextView): Unit =
      if (status.pendingDeposits.nonEmpty) {
        view setText getString(ta_pending_deposit)
        setVis(isVisible = true, view = view)
      } else if (status.pendingWithdraws.nonEmpty) {
        val humanDate = WalletApp.when(status.withdrawDate, WalletApp.app.dateFormat)
        view setText getString(R.string.ta_withdraw_when).format(humanDate)
        setVis(isVisible = true, view = view)
      }

    def updateView(status: LinkClient.AssetStatus, showTaExtended: Boolean): Unit = {
      taBalancesContainer.removeAllViewsInLayout
      taLoansContainer.removeAllViewsInLayout
      taExtended.removeAllViewsInLayout
      updateStatus(status, taInfo)

      val amount = Btc(status.totalFunds.withdrawable).toSatoshi.toMilliSatoshi
      val parent = getLayoutInflater.inflate(R.layout.frag_two_sided_item_ta, null)
      val item = new TwoSidedItem(parent, status.asset.kind, denom.parsedTT(amount, cardIn, cardZero).html)
      item.firstItem.setCompoundDrawablesWithIntrinsicBounds(logo, 0, 0, 0)
      taBalancesContainer.addView(parent)

      for (loan <- status.activeLoans) {
        val apr = Denomination.formatRoi.format(loan.roi)
        val daysLeft = WalletApp.app.plurOrZero(daysLeftRes, loan.daysLeft.toInt)
        val parent = getLayoutInflater.inflate(R.layout.frag_two_sided_item_ta, null)
        val amount = denom.parsedTT(Btc(loan.amount).toSatoshi.toMilliSatoshi, cardIn, cardZero)
        val interest = denom.directedTT(Btc(loan.interest).toSatoshi.toMilliSatoshi, MilliSatoshi(0L), cardOut, cardIn, cardZero, isIncoming = true)
        val item = new TwoSidedItem(parent, s"APR $apr<br><small><tt>$daysLeft</tt></small>".html, s"$amount<br><small>$interest</small>".html)
        item.firstItem.setCompoundDrawablesWithIntrinsicBounds(logo, 0, 0, 0)
        taLoansContainer.addView(parent)
      }

      lazy val getLoanAdButton: TextView = addFlowChip(taExtended, getString(ta_loan), R.drawable.border_white) {
        val onOk = bringAddressSend(WalletApp.btc, _: LinkClient.LoanAd, loanTitle, txSendProxyTa).run
        new ButtonCall("get-loan-ad", onOk, getLoanAdButton) send LinkClient.GetLoanAd(BTC)
      }

      def showOptionsForm(data: LinkClient.WithdrawOptions) = UITask {
        val options = data.options.sortBy(_.stamp)(Ordering[Long].reverse)
        val started = data.withdraws.filter(_.started).flatMap(_.ws).toSet
        val selected = data.withdraws.flatMap(_.ws).toSet
        val list = new ListView(me)

        val labels = options.map { option =>
          denom.directedTT(option.msat, option.msat,
            cardOut, cardIn, cardZero, option.amount > 0).html
        }.toArray

        val adapter = new ArrayAdapter(me, R.layout.frag_checkbox, R.id.info, labels) {
          override def isEnabled(position: Int): Boolean = options(position) match { case option =>
            option.withdrawable && !started.contains(option.ws)
          }

          override def areAllItemsEnabled: Boolean = false
          override def getView(position: Int, cv: View, parent: ViewGroup): View = {
            val view = super.getView(position, cv, parent).asInstanceOf[LinearLayout]
            val text = view.findViewById(R.id.info).asInstanceOf[CheckedTextView]
            val flow = view.findViewById(R.id.details).asInstanceOf[FlowLayout]
            val enabled = isEnabled(position)
            val option = options(position)

            flow.removeAllViewsInLayout
            val date = WalletApp.when(new Date(option.stamp), WalletApp.app.dateFormat)
            addFlowChip(flow, option.ws.kind.label, R.drawable.border_gray, None)
            addFlowChip(flow, date, R.drawable.border_gray, None)

            if (enabled) view setAlpha 1.0F else view setAlpha 0.35F
            text setChecked list.isItemChecked(position)
            view setEnabled enabled
            view
          }
        }

        val msg = getString(ta_withdraw_options)
        val title = new TitleView(me getString ta_withdraw_title)
        val info = addFlowChip(title.flow, msg, R.drawable.border_white, None)

        def pending = for {
          (option, idx) <- options.zipWithIndex
          if !started.contains(option.ws)
          if list.isItemChecked(idx)
          if option.withdrawable
        } yield option

        def updateTotal = {
          val totalCanSend = pending.map(_.msat).sum
          val formatted = "<b>sum</b> " + denom.parsedTT(totalCanSend, cardIn, cardZero)
          if (totalCanSend > 0L.msat) info.setText(formatted.html) else info.setText(msg)
        }

        def send(alert: AlertDialog) = {
          val sources = pending.map(_.ws)
          requestWithdraw(sources)
          alert.dismiss
        }

        list setOnItemClickListener new OnListItemClickListener {
          def onItemClicked(pos: Int): Unit = {
            adapter.notifyDataSetChanged
            updateTotal
          }
        }

        val builder = titleBodyAsViewBuilder(title.view, list)
        mkCheckForm(send, none, builder, dialog_ok, dialog_cancel)
        list setChoiceMode AbsListView.CHOICE_MODE_MULTIPLE
        list setAdapter adapter

        for {
          option \ pos <- options.zipWithIndex
          checked = selected.contains(option.ws)
        } list.setItemChecked(pos, checked)
        updateTotal
      }.run

      def requestWithdraw(ws: List[WithdrawSource] = Nil): Unit = WalletApp.btc.electrum.specs.values.find(_.info.core.attachedMaster.isEmpty).map(_.data.keys) match {
        case Some(keys) => new ButtonCall("schedule-withdraw", none, withdrawButton) send LinkClient.WithdrawReq(BTC, keys.ewt.textAddress(keys.accountKeys.head), ws)
        case None => WalletApp.app.quickToast(error_no_wallet)
      }

      lazy val withdrawButton: TextView = addFlowChip(taExtended, getString(ta_withdraw), R.drawable.border_white) {
        new ButtonCall("get-withdraw-options", showOptionsForm, withdrawButton) send LinkClient.GetWithdrawOptions(BTC)
      }

      getLoanAdButton
      withdrawButton

      addFlowChip(taExtended, getString(ta_support), R.drawable.border_white) {
        browse("mailto:contact@tactical-advantage.trading")
      }

      addFlowChip(taExtended, getString(ta_logout), R.drawable.border_white) {
        // Force-disconnect after logging out to not receive state updates
        WalletApp.linkClient ! LinkClient.LoggedOut
        WalletApp.linkClient.ws.disconnect
      }

      // Run this last because populating elements forces flow to become visible
      setVisMany(status.activeLoans.nonEmpty -> taLoansTitle, showTaExtended -> taExtended)
    }
  }

  class WalletCardsViewHolder {
    var isEarnAccountExpanded = false
    val view = getLayoutInflater.inflate(R.layout.frag_wallet_cards, null).asInstanceOf[LinearLayout]
    val holder = view.findViewById(R.id.chainCardsContainer).asInstanceOf[LinearLayout]
    val recentActivity = view.findViewById(R.id.recentActivity).asInstanceOf[View]
    val ecxPrice = view.findViewById(R.id.ecxPrice).asInstanceOf[TextView]
    val btcPrice = view.findViewById(R.id.btcPrice).asInstanceOf[TextView]
    val manager = new WalletCardManager(holder)

    // Settings region
    val settingsContainer = view.findViewById(R.id.settingsContainer).asInstanceOf[LinearLayout]
    val devInfo = me clickableTextField settingsContainer.findViewById(R.id.devInfo).asInstanceOf[TextView]
    val settingsButtons = settingsContainer.findViewById(R.id.settingsButtons).asInstanceOf[FlowLayout]
    val coin = 100000000000L.msat

    devInfo.setText(getString(dev_info).html)

    def showTaCard = {
      WalletApp.setShowTaCard(show = true)
      DbStreams.next(DbStreams.walletStream)
      WalletApp.initTaCard
    }

    def attachWallet = showMnemonicInput(action_recovery_phrase_title) { mnemonic =>
      val master = MasterKeys.fromSeed(MnemonicCode.toSeed(mnemonic, new String).toArray).bitcoinMaster
      Seq(WalletApp.btc -> ElectrumWallet.BIP84, WalletApp.btc -> ElectrumWallet.BIP44, WalletApp.btc -> ElectrumWallet.BIP32,
        WalletApp.ecx -> ElectrumWallet.BIP84, WalletApp.ecx -> ElectrumWallet.BIP44, WalletApp.ecx -> ElectrumWallet.BIP32
      ).foreach {
        case (group, walletType) =>
          group.attachWallet(master, walletType)
      }
    }

    def makeCards = {
      lazy val taClientCard = new TaWalletCard(this) {
        override def onTap: Unit = WalletApp.linkClient.data match {
          case LinkClient.LoggedOut => bringTaSignInDialogEmail(me getString ta_login_title_email)
          case _ => runAnd(isEarnAccountExpanded = !isEarnAccountExpanded)(this.updateView)
        }

        override def hide: Unit = {
          WalletApp.setShowTaCard(show = false)
          DbStreams.next(DbStreams.walletStream)
        }
      }

      val coinCards = for {
        group <- List(WalletApp.ecx, WalletApp.btc)
        xPub <- group.electrum.specs.keys.toList
      } yield new CoinWalletCard(xPub, group) {
        override def onTap: Unit = goToWithValue(classOf[QRCoinActivity], group -> xPub)
        override def hide: Unit = group.removeWallet(key = xPub)
      }

      if (!WalletApp.getShowTaCard) coinCards
      else coinCards :+ taClientCard
    }

    def resetCards: Unit = {
      holder.removeAllViewsInLayout
      manager.init(makeCards)
      updateView
    }

    def updateView: Unit = {
      val btcChange = WalletApp.btc.fiatRates.info.pctDifference(WalletApp.fiatCode).getOrElse(new String)
      val ecxChange = WalletApp.ecx.fiatRates.info.pctDifference(WalletApp.fiatCode).getOrElse(new String)
      val btcUnitRate = WalletApp.msatInFiatHuman(WalletApp.btc.fiatRates, WalletApp.fiatCode, coin, Denomination.formatFiatShort)
      val ecxUnitRate = WalletApp.msatInFiatHuman(WalletApp.ecx.fiatRates, WalletApp.fiatCode, coin, Denomination.formatFiatShort)
      walletCards.btcPrice.setText(s"BTC &middot; $btcUnitRate $btcChange".trim.html)
      walletCards.ecxPrice.setText(s"ECX &middot; $ecxUnitRate $ecxChange".trim.html)
      manager.cardViews.foreach(_.updateView)

      settingsButtons.removeAllViewsInLayout
      setVis(isVisible = isSettingsOn, view = settingsButtons)
      for (view <- walletCards.manager.cardViews) setVis(isSettingsOn, view.cardButtons)

      if (isSettingsOn) {
        val msg = getString(settings_show)
        val hasNativeBtc = WalletApp.btc.electrum.specs.values.exists(spec => spec.info.core.attachedMaster.isEmpty && spec.info.core.walletType == ElectrumWallet.BIP84)
        val hasNativeEcx = WalletApp.ecx.electrum.specs.values.exists(spec => spec.info.core.attachedMaster.isEmpty && spec.info.core.walletType == ElectrumWallet.BIP84)

        if (!hasNativeBtc) addFlowChip(settingsButtons, msg.format(WalletApp.btc.ticker), R.drawable.border_white) {
          WalletApp.btc postInitWallet WalletApp.btc.createWallet(WalletApp.secret.keys.bitcoinMaster, ElectrumWallet.BIP84)
        }

        if (!hasNativeEcx) addFlowChip(settingsButtons, msg.format(WalletApp.ecx.ticker), R.drawable.border_white) {
          WalletApp.ecx postInitWallet WalletApp.ecx.createWallet(WalletApp.secret.keys.bitcoinMaster, ElectrumWallet.BIP84)
        }

        if (!WalletApp.getShowTaCard) addFlowChip(settingsButtons, getString(settings_show_ta), R.drawable.border_white)(showTaCard)
        addFlowChip(settingsButtons, getString(settings_view_recovery_phrase), R.drawable.border_white)(viewRecoveryCode)
        addFlowChip(settingsButtons, getString(settings_attach_wallet), R.drawable.border_white)(attachWallet)
      }
    }
  }
}