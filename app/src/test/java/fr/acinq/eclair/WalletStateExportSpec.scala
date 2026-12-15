package fr.acinq.eclair

import fr.acinq.bitcoin.MnemonicCode
import immortan.crypto.{ChannelBackup, WalletStateExport}
import org.junit.Assert.{assertEquals, assertNotEquals, assertTrue}
import org.junit.Test
import scodec.bits.{ByteVector, HexStringSyntax}

class WalletStateExportSpec {
  val seed: ByteVector = MnemonicCode.toSeed("abandon abandon abandon abandon abandon abandon abandon abandon abandon abandon abandon about", passphrase = new String)
  val files: Map[String, ByteVector] = Map("meta.json" -> ByteVector("""{"network":"mainnet"}""".getBytes("UTF-8")), "misc.db" -> hex"000102")

  // Sealed with Python cryptography and nonce 07 * 12, scripts/test_decrypt_wallet_state.py checks the same vector
  val referenceExport: ByteVector = ByteVector.fromValidHex(
    "564c53540107070707070707070707070739513be6160e6b9a61972e3ed77a61fc7b8442c8b84555ed96486e5831edb5b4661cd3" +
    "039ec01d82d39bcb6a38b89837687c718c4b6a1358bb1ef7bda1f74a8f4142b379d61e714d58c7bde42f02da9232723fe223a489" +
    "cb2d836d311f29d8a9822ef1e5f69591ac849c1e5aa88c511830abe7764b2ed555a3d15a81414529bfb94956b2cbaba9e5e24093" +
    "8c57e4138b113d180f017589b0f1bbfb1595cb72f5287230bae85fb8100edaf16fedd86a616adb63cce410655ef7aec72067dcb6" +
    "7678330f97855ad16a42153f55525de1df63f2e1330b2d8eb372ed29bb0f1c8bbfc101ae08aff9ed4c1c2efd5ca32ce519c5251d" +
    "d3eaef1c71")

  @Test
  def decryptsReferenceExport: Unit =
    assertEquals(files, WalletStateExport.decrypt(referenceExport, seed).get)

  @Test
  def filesSurviveEncryption: Unit = {
    val database = ByteVector.view(Array.tabulate[Byte](100000)(_.toByte))
    val many = files ++ Map("essential.db" -> database, "empty" -> ByteVector.empty)
    assertEquals(many, WalletStateExport.decrypt(WalletStateExport.encrypt(many, seed), seed).get)
  }

  @Test
  def eachExportUsesFreshNonce: Unit =
    assertNotEquals(WalletStateExport.encrypt(files, seed), WalletStateExport.encrypt(files, seed))

  @Test
  def invalidExportsAreRejected: Unit = {
    val encrypted = WalletStateExport.encrypt(files, seed)
    assertTrue(WalletStateExport.decrypt(encrypted, ByteVector.fill(64)(3)).isFailure)
    assertTrue(WalletStateExport.decrypt(encrypted.dropRight(1), seed).isFailure)
    assertTrue(WalletStateExport.decrypt(hex"564c535402" ++ encrypted.drop(5), seed).isFailure)
    assertTrue(WalletStateExport.decrypt(encrypted.take(10), seed).isFailure)
    assertTrue(WalletStateExport.decrypt(ByteVector.empty, seed).isFailure)
  }

  @Test
  def channelBackupKeyDoesNotOpenExport: Unit = {
    val channelBackup = ChannelBackup.encrypt(ChannelBackup(hex"000102", None), seed)
    assertTrue(WalletStateExport.decrypt(channelBackup, seed).isFailure)
    assertTrue(ChannelBackup.decrypt(WalletStateExport.encrypt(files, seed), seed).isFailure)
  }
}
