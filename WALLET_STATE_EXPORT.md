# Wallet state export

**Settings → Export wallet state** writes the whole local state of the wallet into one
encrypted file, for debugging wallet bugs. It is not a backup: the app has no way to
import it. Channel backups remain the way to restore channels.

## What is inside

| File           | Contents                                                                                     |
|----------------|----------------------------------------------------------------------------------------------|
| `misc.db`      | Transactions, payments, LNURL-pay records, chain wallets, Electrum headers, the error log, the `data` key-value table |
| `essential.db` | Channels, HTLC infos, preimages                                                              |
| `meta.json`    | App version and flavor, network, chain hash, export time (UTC), Android SDK level, device model, every app setting from `prefs` |

The graph database (`graph.db`) is left out: it is public gossip, tens of megabytes, and
the app resyncs it.

Each database is an ordinary self-contained SQLite file. It is a copy taken while the
database's write lock was held, with its WAL folded in, so it is consistent and does not
need a `-wal` file next to it.

The wallet secret record (`label-format` and `label-secret-encryption` in the `data`
table of `misc.db`) is deleted from the copy, and the copy is vacuumed so the deleted
bytes do not stay in free pages. The export never contains the recovery phrase or
the seed.

**Decrypted, it still holds keys that spend money.** Every normal channel row of the `channel` table
in `essential.db` contains the channel's private keys (funding, revocation, payment,
delayed payment and HTLC keys, see `channelKeysCodec` in `ChannelCodecs.scala`).
Whoever gets the decrypted `essential.db`, or one `channel` row, can broadcast your
commitment and sweep your side of that channel without ever knowing the seed. `misc.db`
also holds the xpubs of attached hardware wallets, which reveal their whole history.

## Decrypting

You need the wallet's 12-word recovery phrase. Do this only on a computer you trust:
whoever has the phrase controls the funds.

```
pip install cryptography        # or: nix shell nixpkgs#python3Packages.cryptography
python3 scripts/decrypt_wallet_state.py valet-state-mainnet-20261215-101500.bin
Recovery phrase: ********
valet-state-mainnet-20261215-101500.bin.d/essential.db  163840 bytes
valet-state-mainnet-20261215-101500.bin.d/meta.json  1024 bytes
valet-state-mainnet-20261215-101500.bin.d/misc.db  2097152 bytes
```

The script prompts for the phrase without echo, or reads it from stdin when stdin is
not a terminal. It never takes the phrase as an argument, because arguments are saved in
the shell history and other users can see them in the process list. `-o DIR` picks the
output directory, which must not exist yet. Files are created readable by you only.

A wrong phrase and a damaged file give the same error: the authentication tag does not
match, so nothing is written.

To report a bug, decrypt the file yourself and share only the facts asked for: a log
line, a payment status, a channel's state name or balance. Never share `essential.db`
or `channel` rows whole. **Nobody needs your recovery phrase to help you, Valet
developers included: never give it to anyone.** Someone who asks for it, or for the
decrypted channel data, is trying to take your funds.

## Looking at the data

```
sqlite3 misc.db '.tables'
sqlite3 misc.db 'SELECT * FROM log ORDER BY id DESC LIMIT 20'
sqlite3 essential.db 'SELECT chanid, length(data) FROM channel'
```

Table layouts are defined in `app/src/main/java/immortan/sqlite/Table.scala`. Many
columns hold scodec-encoded binary data, for example channel states in
`essential.db` (`ChannelCodecs` / `HostedChannelCodecs`) or chain wallet data in
`misc.db` (`persistentDataCodec`). The quickest way to decode those is a unit test or a
Scala REPL with the app classes on the classpath.

## File format

All integers are big-endian, lengths are in bytes.

```
offset  length  field
0       4       magic "VLST" (56 4c 53 54)
4       1       version, 0x01
5       12      nonce, random for every export
17      n       ciphertext
17+n    16      Poly1305 tag
```

- **Cipher:** ChaCha20-Poly1305 AEAD (RFC 8439). The associated data is the 5 header
  bytes, so the magic and version are authenticated too.
- **Key:** `HMAC-SHA256(key = "valet-wallet-state-export", message = seed)`. The key
  is the ASCII label and the message is the seed. Channel backups use `SHA256(seed)`, so
  the two files never share a key.
- **Seed:** the BIP39 seed of the recovery phrase with an empty passphrase:
  `PBKDF2-HMAC-SHA512(password = words joined by single spaces, salt = "mnemonic", 2048 iterations, 64 bytes)`.
- **Plaintext:** a zip archive with one flat entry per file listed above.

Decryption in a few lines of Python, without the script:

```python
import getpass, hashlib, hmac, io, zipfile
from cryptography.hazmat.primitives.ciphers.aead import ChaCha20Poly1305

phrase = getpass.getpass("Recovery phrase: ")
seed = hashlib.pbkdf2_hmac("sha512", " ".join(phrase.split()).encode(), b"mnemonic", 2048)
key = hmac.new(b"valet-wallet-state-export", seed, hashlib.sha256).digest()
blob = open("valet-state.bin", "rb").read()
assert blob[:5] == b"VLST\x01"
archive = ChaCha20Poly1305(key).decrypt(blob[5:17], blob[17:], blob[:5])
zipfile.ZipFile(io.BytesIO(archive)).extractall("valet-state")
```

The app side is `immortan.crypto.WalletStateExport`. `WalletStateExportSpec` and
`scripts/test_decrypt_wallet_state.py` check the same reference export, so the app and
the script cannot drift apart unnoticed.
