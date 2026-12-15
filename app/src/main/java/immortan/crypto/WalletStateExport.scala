package immortan.crypto

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.util.zip.{ZipEntry, ZipInputStream, ZipOutputStream}

import com.google.common.io.ByteStreams
import fr.acinq.eclair.crypto.ChaCha20Poly1305
import fr.acinq.eclair.randomBytes
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec
import scodec.bits.ByteVector

import scala.util.Try

// Whole local wallet state for debugging: named files packed into a zip archive and sealed with a seed-derived key.
// Layout: "VLST" ++ version ++ 12-byte nonce ++ ChaCha20-Poly1305 ciphertext ++ 16-byte tag, the header is authenticated.
// The key differs from the channel backup key, so neither file opens as the other. See WALLET_STATE_EXPORT.md.
object WalletStateExport {
  final val HEADER: ByteVector = ByteVector("VLST".getBytes("US-ASCII")) :+ 1.toByte
  private final val NONCE_LENGTH = 12
  private final val TAG_LENGTH = 16
  private final val KEY_LABEL = "valet-wallet-state-export"

  def key(seed: ByteVector): ByteVector = {
    val mac = Mac.getInstance("HmacSHA256")
    mac.init(new SecretKeySpec(KEY_LABEL.getBytes("US-ASCII"), "HmacSHA256"))
    ByteVector.view(mac doFinal seed.toArray)
  }

  def encrypt(files: Map[String, ByteVector], seed: ByteVector): ByteVector = {
    val nonce = randomBytes(NONCE_LENGTH)
    val (ciphertext, tag) = ChaCha20Poly1305.encrypt(key(seed), nonce, zip(files), HEADER)
    HEADER ++ nonce ++ ciphertext ++ tag
  }

  def decrypt(export: ByteVector, seed: ByteVector): Try[Map[String, ByteVector]] = Try {
    require(export.startsWith(HEADER) && export.size >= HEADER.size + NONCE_LENGTH + TAG_LENGTH, "Not a wallet state export")
    val (nonce, body) = export.drop(HEADER.size).splitAt(NONCE_LENGTH)
    val (ciphertext, tag) = body.splitAt(body.size - TAG_LENGTH)
    unzip(ChaCha20Poly1305.decrypt(key(seed), nonce, ciphertext, HEADER, tag))
  }

  private def zip(files: Map[String, ByteVector]): ByteVector = {
    val bytes = new ByteArrayOutputStream
    val stream = new ZipOutputStream(bytes)
    for ((name, content) <- files) {
      stream.putNextEntry(new ZipEntry(name))
      stream.write(content.toArray)
      stream.closeEntry
    }
    stream.close
    ByteVector.view(bytes.toByteArray)
  }

  private def unzip(archive: ByteVector): Map[String, ByteVector] = {
    val stream = new ZipInputStream(new ByteArrayInputStream(archive.toArray))
    Iterator.continually(stream.getNextEntry).takeWhile(null != _).map { entry =>
      entry.getName -> ByteVector.view(ByteStreams toByteArray stream)
    }.toMap
  }
}
