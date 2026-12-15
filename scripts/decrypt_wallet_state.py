#!/usr/bin/env python3
"""Decrypt a Valet wallet state export, see WALLET_STATE_EXPORT.md for the format.

    python3 scripts/decrypt_wallet_state.py valet-state-mainnet-20261215-101500.bin

The recovery phrase is prompted for without echo, or read from stdin when it is not
a terminal. It is never taken from the command line: arguments end up in the shell
history and are visible to other users in the process list.
"""

import argparse
import getpass
import hashlib
import hmac
import io
import os
import shutil
import sys
import unicodedata
import zipfile

from cryptography.exceptions import InvalidTag
from cryptography.hazmat.primitives.ciphers.aead import ChaCha20Poly1305

HEADER = b"VLST\x01"
NONCE_LENGTH = 12
KEY_LABEL = b"valet-wallet-state-export"

KEYS_WARNING = ("essential.db holds channel private keys: anyone who gets the file or a channel row can take "
                "channel funds. Never share it whole, and never share your recovery phrase.")


class DecryptionError(Exception):
    pass


def seed_from_mnemonic(mnemonic):
    # BIP39 seed with an empty passphrase, which is what Valet uses
    words = unicodedata.normalize("NFKD", mnemonic).lower().split()
    return hashlib.pbkdf2_hmac("sha512", " ".join(words).encode("utf-8"), b"mnemonic", 2048)


def export_key(seed):
    return hmac.new(KEY_LABEL, seed, hashlib.sha256).digest()


def decrypt(blob, seed):
    if not blob.startswith(HEADER):
        raise DecryptionError("not a Valet wallet state export, or a newer format version")
    nonce, sealed = blob[len(HEADER):len(HEADER) + NONCE_LENGTH], blob[len(HEADER) + NONCE_LENGTH:]
    try:
        archive = ChaCha20Poly1305(export_key(seed)).decrypt(nonce, sealed, HEADER)
    except (InvalidTag, ValueError):
        raise DecryptionError("wrong recovery phrase, or the file is damaged") from None
    with zipfile.ZipFile(io.BytesIO(archive)) as zf:
        return {name: zf.read(name) for name in zf.namelist()}


def write_files(files, out_dir):
    for name in files:
        if name in ("", ".", "..") or os.path.basename(name) != name:
            raise DecryptionError(f"unexpected file name in export: {name!r}")
    os.mkdir(out_dir, 0o700)
    try:
        for name, content in files.items():
            fd = os.open(os.path.join(out_dir, name), os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
            with os.fdopen(fd, "wb") as f:
                f.write(content)
    except BaseException:
        # A half-written directory would pass for a complete export
        shutil.rmtree(out_dir, ignore_errors=True)
        raise


def read_mnemonic():
    if sys.stdin.isatty():
        return getpass.getpass("Recovery phrase: ")
    return sys.stdin.readline()


def main(argv=None):
    parser = argparse.ArgumentParser(description="Decrypt a Valet wallet state export.")
    parser.add_argument("export", help="exported .bin file")
    parser.add_argument("-o", "--output", help="directory to create, default: <export>.d")
    args = parser.parse_args(argv)
    out_dir = args.output or args.export + ".d"
    if os.path.exists(out_dir):
        print(f"error: {out_dir} already exists", file=sys.stderr)
        return 1

    try:
        with open(args.export, "rb") as f:
            blob = f.read()
        files = decrypt(blob, seed_from_mnemonic(read_mnemonic()))
        write_files(files, out_dir)
    except (DecryptionError, OSError) as error:
        print(f"error: {error}", file=sys.stderr)
        return 1

    for name, content in sorted(files.items()):
        print(f"{os.path.join(out_dir, name)}  {len(content)} bytes")
    print(f"warning: {KEYS_WARNING}", file=sys.stderr)
    return 0


if __name__ == "__main__":
    sys.exit(main())
