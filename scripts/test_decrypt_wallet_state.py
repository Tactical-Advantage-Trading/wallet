import io
import os
import stat
import sys
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import decrypt_wallet_state as dws  # noqa: E402

MNEMONIC = "abandon abandon abandon abandon abandon abandon abandon abandon abandon abandon abandon about"

# Produced with nonce 07 * 12, the same vector is checked by WalletStateExportSpec on the app side
REFERENCE_EXPORT = bytes.fromhex(
    "564c53540107070707070707070707070739513be6160e6b9a61972e3ed77a61fc7b8442c8b84555ed96486e5831edb5b4661cd3"
    "039ec01d82d39bcb6a38b89837687c718c4b6a1358bb1ef7bda1f74a8f4142b379d61e714d58c7bde42f02da9232723fe223a489"
    "cb2d836d311f29d8a9822ef1e5f69591ac849c1e5aa88c511830abe7764b2ed555a3d15a81414529bfb94956b2cbaba9e5e24093"
    "8c57e4138b113d180f017589b0f1bbfb1595cb72f5287230bae85fb8100edaf16fedd86a616adb63cce410655ef7aec72067dcb6"
    "7678330f97855ad16a42153f55525de1df63f2e1330b2d8eb372ed29bb0f1c8bbfc101ae08aff9ed4c1c2efd5ca32ce519c5251d"
    "d3eaef1c71"
)

REFERENCE_FILES = {"meta.json": b'{"network":"mainnet"}', "misc.db": b"\x00\x01\x02"}


class SeedTest(unittest.TestCase):
    def test_matches_bip39_reference_vector(self):
        expected = ("5eb00bbddcf069084889a8ab9155568165f5c453ccb85e70811aaed6f6da5fc1"
                    "9a5ac40b389cd370d086206dec8aa6c43daea6690f20ad3d8d48b2d2ce9e38e4")
        self.assertEqual(expected, dws.seed_from_mnemonic(MNEMONIC).hex())

    def test_tolerates_case_and_whitespace(self):
        messy = "  " + MNEMONIC.upper().replace(" ", " \n\t ") + "\n"
        self.assertEqual(dws.seed_from_mnemonic(MNEMONIC), dws.seed_from_mnemonic(messy))


class DecryptTest(unittest.TestCase):
    def test_reference_export(self):
        self.assertEqual(REFERENCE_FILES, dws.decrypt(REFERENCE_EXPORT, dws.seed_from_mnemonic(MNEMONIC)))

    def test_wrong_phrase_is_rejected(self):
        seed = dws.seed_from_mnemonic(MNEMONIC.replace("about", "abandon"))
        with self.assertRaises(dws.DecryptionError):
            dws.decrypt(REFERENCE_EXPORT, seed)

    def test_tampered_header_is_rejected(self):
        tampered = b"VLST\x02" + REFERENCE_EXPORT[5:]
        with self.assertRaises(dws.DecryptionError):
            dws.decrypt(tampered, dws.seed_from_mnemonic(MNEMONIC))

    def test_truncated_export_is_rejected(self):
        for blob in (REFERENCE_EXPORT[:-1], REFERENCE_EXPORT[:10], b""):
            with self.assertRaises(dws.DecryptionError):
                dws.decrypt(blob, dws.seed_from_mnemonic(MNEMONIC))


class WriteFilesTest(unittest.TestCase):
    def test_files_are_private_to_the_user(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = os.path.join(tmp, "out")
            dws.write_files(REFERENCE_FILES, out)
            self.assertEqual(0o700, stat.S_IMODE(os.stat(out).st_mode))
            for name, content in REFERENCE_FILES.items():
                path = os.path.join(out, name)
                self.assertEqual(0o600, stat.S_IMODE(os.stat(path).st_mode))
                with open(path, "rb") as f:
                    self.assertEqual(content, f.read())

    def test_names_leaving_the_directory_are_rejected(self):
        for name in ("../escape", "/etc/passwd", "sub/file", "..", ""):
            with tempfile.TemporaryDirectory() as tmp:
                with self.assertRaises(dws.DecryptionError):
                    dws.write_files({name: b"x"}, os.path.join(tmp, "out"))
                self.assertFalse(os.path.exists(os.path.join(tmp, "escape")))

    def test_existing_directory_is_not_overwritten(self):
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(FileExistsError):
                dws.write_files(REFERENCE_FILES, tmp)


class MainTest(unittest.TestCase):
    def run_main(self, args, stdin_text):
        stdout, stderr = io.StringIO(), io.StringIO()
        with mock.patch("sys.stdin", io.StringIO(stdin_text)), redirect_stdout(stdout), redirect_stderr(stderr):
            code = dws.main(args)
        return code, stdout.getvalue(), stderr.getvalue()

    def test_decrypts_into_directory_next_to_export(self):
        with tempfile.TemporaryDirectory() as tmp:
            export = os.path.join(tmp, "valet-state.bin")
            with open(export, "wb") as f:
                f.write(REFERENCE_EXPORT)
            code, stdout, stderr = self.run_main([export], MNEMONIC + "\n")
            self.assertEqual(0, code)
            with open(os.path.join(tmp, "valet-state.bin.d", "misc.db"), "rb") as f:
                self.assertEqual(REFERENCE_FILES["misc.db"], f.read())
            self.assertIn("meta.json", stdout)
            self.assertNotIn("abandon", stdout)
            self.assertIn("private keys", stderr)

    def test_wrong_phrase_writes_nothing(self):
        with tempfile.TemporaryDirectory() as tmp:
            export = os.path.join(tmp, "valet-state.bin")
            with open(export, "wb") as f:
                f.write(REFERENCE_EXPORT)
            out = os.path.join(tmp, "out")
            code, _, stderr = self.run_main([export, "-o", out], "zoo " * 12)
            self.assertEqual(1, code)
            self.assertIn("recovery phrase", stderr)
            self.assertFalse(os.path.exists(out))

    def test_existing_output_is_refused_before_asking_for_phrase(self):
        with tempfile.TemporaryDirectory() as tmp:
            export = os.path.join(tmp, "valet-state.bin")
            with open(export, "wb") as f:
                f.write(REFERENCE_EXPORT)
            with mock.patch.object(dws, "read_mnemonic") as read_mnemonic:
                code, _, stderr = self.run_main([export, "-o", tmp], "")
            self.assertEqual(1, code)
            self.assertIn("already exists", stderr)
            read_mnemonic.assert_not_called()

    def test_missing_export_is_a_clean_error(self):
        with tempfile.TemporaryDirectory() as tmp:
            code, _, stderr = self.run_main([os.path.join(tmp, "absent.bin")], MNEMONIC)
            self.assertEqual(1, code)
            self.assertIn("absent.bin", stderr)

    def test_failed_write_leaves_no_partial_output(self):
        with tempfile.TemporaryDirectory() as tmp:
            export = os.path.join(tmp, "valet-state.bin")
            with open(export, "wb") as f:
                f.write(REFERENCE_EXPORT)
            out = os.path.join(tmp, "out")
            with mock.patch.object(dws.os, "fdopen", side_effect=OSError(28, "No space left on device")):
                code, _, stderr = self.run_main([export, "-o", out], MNEMONIC)
            self.assertEqual(1, code)
            self.assertIn("No space left", stderr)
            self.assertFalse(os.path.exists(out))


if __name__ == "__main__":
    unittest.main()
