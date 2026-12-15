package finance.valet

import java.io.File

import android.database.sqlite.SQLiteDatabase
import androidx.test.ext.junit.runners.AndroidJUnit4
import com.google.common.io.Files
import finance.valet.utils.WalletStateSnapshot
import immortan.sqlite.SQLiteData
import org.junit.Assert.{assertEquals, assertFalse}
import org.junit.Test
import org.junit.runner.RunWith
import scodec.bits.ByteVector


@RunWith(classOf[AndroidJUnit4])
class WalletStateSnapshotSpec {

  @Test
  def walletSecretDoesNotReachMiscSnapshot: Unit = {
    val dbName = DBSpec.randomDBName
    val misc = DBSpec.getRandomMiscInterface
    val data = new SQLiteData(misc)
    // A legacy record keeps the secret in plaintext, the marker makes its bytes easy to find
    val secret = ByteVector.fill(64)(0x5a)
    data.put(SQLiteData.LABEL_FORMAT, secret.toArray)
    data.put(SQLiteData.LABEL_SECRET_ENCRYPTION, Array[Byte](1))
    data.put("label-kept", "kept".getBytes("UTF-8"))

    val workDir = new File(WalletApp.app.getCacheDir, dbName)
    workDir.mkdirs
    val snapshot = WalletStateSnapshot.snapshot(WalletApp.app, misc, misc.getDatabaseName, workDir)(WalletStateSnapshot.dropSecret)
    // Android SQLite is built with secure_delete, so this pins dropSecret; the VACUUM after it covers builds without
    // secure_delete, where a deleted record stays in free pages, it can not be switched off for the copy from here
    assertFalse(snapshot containsSlice secret)

    val exported = new File(workDir, "exported.db")
    Files.write(snapshot.toArray, exported)
    val database = SQLiteDatabase.openDatabase(exported.getPath, null, SQLiteDatabase.OPEN_READONLY)
    val cursor = database.rawQuery("SELECT label FROM data ORDER BY label", null)
    val labels = Iterator.continually(cursor).takeWhile(_.moveToNext).map(_ getString 0).toList
    cursor.close
    database.close
    assertEquals(List("label-kept"), labels)
  }
}
