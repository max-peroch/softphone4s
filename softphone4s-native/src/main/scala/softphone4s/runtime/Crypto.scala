package softphone4s.runtime

import java.io.FileInputStream
import scala.util.Using

/** The primitives SIP and SRTP are made of, as Scala Native has them. It has no
  * `javax.crypto` and no `java.security.MessageDigest`, so AES, the digests and
  * HMAC are written in Scala (`Aes`, `Hashes`), and the random bytes come from
  * `/dev/urandom`. The same object, with the same members, is in `jvm` and
  * `js`.
  *
  * These are plain software versions, not hardened against cache timing: the
  * AES and the SHA-256 read tables at places that depend on the data. Replace
  * them with calls to libcrypto before a key that matters goes through them.
  */
private[softphone4s] object Crypto {

  /** `blocks`, a whole number of 16-byte blocks, each encrypted with AES under
    * `key`, with no chaining and no padding (ECB, which is a block cipher used
    * by itself: the counter mode of RFC 3711 §4.1.1 is made on top of it). The
    * size of the key, 16, 24 or 32 bytes, picks AES-128, -192 or -256 (FIPS 197
    * §5.1). A key of another size gives no output.
    */
  def aesEcb(key: Array[Byte], blocks: Array[Byte]): Array[Byte] =
    Aes.expand(key) match {
      case None        => new Array[Byte](0)
      case Some(round) =>
        val out = new Array[Byte](blocks.length - blocks.length % 16)
        var at  = 0 // marked hot loop: one block at a time
        while (at < out.length) {
          Aes.encryptBlock(round, blocks, at, out)
          at += 16
        }
        out
    }

  /** HMAC-SHA1 of `data` under `key` (RFC 2104 §2), 20 bytes. */
  def hmacSha1(key: Array[Byte], data: Array[Byte]): Array[Byte] = {
    val block  = 64
    val hashed =
      if (key.length > block) Hashes.digest("SHA-1", key).getOrElse(key)
      else key
    val padded = java.util.Arrays.copyOf(hashed, block)
    val inner  = padded.map(b => (b ^ 0x36).toByte) ++ data
    val outer  = padded.map(b => (b ^ 0x5c).toByte) ++
      Hashes.digest("SHA-1", inner).getOrElse(Array.emptyByteArray)
    Hashes.digest("SHA-1", outer).getOrElse(Array.emptyByteArray)
  }

  /** The digest of `text` as UTF-8, by the algorithm named as Java names them:
    * `MD5` or `SHA-256` (and `SHA-1`). Nothing for another name.
    */
  def digest(algorithm: String, text: String): Array[Byte] =
    Hashes.digest(algorithm, text).getOrElse(Array.emptyByteArray)

  /** Whether the two are equal, in a time that does not depend on where they
    * differ, so that a check of a secret does not tell how much of it is right.
    */
  def equal(a: Array[Byte], b: Array[Byte]): Boolean = {
    val same = a.length == b.length
    val n    = if (same) a.length else 0
    var diff = 0 // marked hot loop: no early exit, whatever the bytes are
    var i    = 0
    while (i < n) {
      diff |= a(i) ^ b(i)
      i += 1
    }
    same && diff == 0
  }

  /** `n` bytes nobody can predict, read from `/dev/urandom`. If it cannot be
    * read the process cannot make a key or a nonce, and the read fails with its
    * exception: bytes that anybody can guess are worse than a stop.
    */
  def randomBytes(n: Int): Array[Byte] =
    Using.resource(new FileInputStream("/dev/urandom")) { in =>
      in.readNBytes(n)
    }
}
