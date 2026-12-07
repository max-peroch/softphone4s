package softphone4s.runtime

import java.nio.charset.StandardCharsets.UTF_8

/** MD5 (RFC 1321), SHA-1 and SHA-256 (FIPS 180-4), because Scala Native has no
  * `java.security.MessageDigest`. Each takes the whole input: a SIP message or
  * a credential, not a stream.
  */
private[runtime] object Hashes {

  /** The digest of `data` by `algorithm`, as Java names them: `MD5`, `SHA-1` or
    * `SHA-256`; `None` for any other name.
    */
  def digest(algorithm: String, data: Array[Byte]): Option[Array[Byte]] =
    algorithm match {
      case "MD5"     => Some(md5(data))
      case "SHA-1"   => Some(sha1(data))
      case "SHA-256" => Some(sha256(data))
      case _         => None
    }

  def digest(algorithm: String, text: String): Option[Array[Byte]] =
    digest(algorithm, text.getBytes(UTF_8))

  /** `data`, a 1 bit, zeros, and the length in bits in 8 bytes (RFC 1321 §3.1,
    * §3.2; FIPS 180-4 §5.1.1), a whole number of 64-byte blocks. Big-endian
    * length for the SHAs, little-endian for MD5.
    */
  private def padded(data: Array[Byte], bigEndian: Boolean): Array[Byte] = {
    val total = ((data.length + 8) / 64 + 1) * 64
    val out   = java.util.Arrays.copyOf(data, total)
    out(data.length) = 0x80.toByte
    val bits = data.length.toLong * 8
    var i    = 0
    while (i < 8) {
      val shift = if (bigEndian) 56 - 8 * i else 8 * i
      out(total - 8 + i) = (bits >>> shift).toByte
      i += 1
    }
    out
  }

  private def bigEndianInt(in: Array[Byte], at: Int): Int =
    ((in(at) & 0xff) << 24) | ((in(at + 1) & 0xff) << 16) |
      ((in(at + 2) & 0xff) << 8) | (in(at + 3) & 0xff)

  private def littleEndianInt(in: Array[Byte], at: Int): Int =
    ((in(at + 3) & 0xff) << 24) | ((in(at + 2) & 0xff) << 16) |
      ((in(at + 1) & 0xff) << 8) | (in(at) & 0xff)

  private def bigEndianBytes(words: Array[Int]): Array[Byte] =
    words.flatMap(w =>
      Array((w >>> 24).toByte, (w >>> 16).toByte, (w >>> 8).toByte, w.toByte)
    )

  private def littleEndianBytes(words: Array[Int]): Array[Byte] =
    words.flatMap(w =>
      Array(w.toByte, (w >>> 8).toByte, (w >>> 16).toByte, (w >>> 24).toByte)
    )

  // MD5 (RFC 1321 §3.4): the table is floor(2^32 * abs(sin(i + 1))).
  private val md5Table: Array[Int] =
    Array.tabulate(64)(i =>
      (math.abs(math.sin(i + 1.0)) * 4294967296.0).toLong.toInt
    )

  private val md5Shifts: Array[Int] =
    Array(7, 12, 17, 22, 5, 9, 14, 20, 4, 11, 16, 23, 6, 10, 15, 21)

  private def md5(data: Array[Byte]): Array[Byte] = {
    val message = padded(data, bigEndian = false)
    val h       = Array(0x67452301, 0xefcdab89, 0x98badcfe, 0x10325476)
    val x       = new Array[Int](16)
    var block   = 0
    while (block < message.length) {
      var i = 0
      while (i < 16) { x(i) = littleEndianInt(message, block + 4 * i); i += 1 }
      var a = h(0)
      var b = h(1)
      var c = h(2)
      var d = h(3)
      i = 0
      while (i < 64) {
        val (f, g) =
          if (i < 16) ((b & c) | (~b & d), i)
          else if (i < 32) ((d & b) | (~d & c), (5 * i + 1) % 16)
          else if (i < 48) (b ^ c ^ d, (3 * i + 5) % 16)
          else (c ^ (b | ~d), (7 * i)              % 16)
        val shift = md5Shifts((i / 16) * 4 + i % 4)
        val sum   = a + f + md5Table(i) + x(g)
        a = d
        d = c
        c = b
        b = b + Integer.rotateLeft(sum, shift)
        i += 1
      }
      h(0) += a
      h(1) += b
      h(2) += c
      h(3) += d
      block += 64
    }
    littleEndianBytes(h)
  }

  // SHA-1 (FIPS 180-4 §6.1)
  private def sha1(data: Array[Byte]): Array[Byte] = {
    val message = padded(data, bigEndian = true)
    val h = Array(0x67452301, 0xefcdab89, 0x98badcfe, 0x10325476, 0xc3d2e1f0)
    val w = new Array[Int](80)
    var block = 0
    while (block < message.length) {
      var t = 0
      while (t < 16) { w(t) = bigEndianInt(message, block + 4 * t); t += 1 }
      while (t < 80) {
        w(t) =
          Integer.rotateLeft(w(t - 3) ^ w(t - 8) ^ w(t - 14) ^ w(t - 16), 1)
        t += 1
      }
      var a = h(0)
      var b = h(1)
      var c = h(2)
      var d = h(3)
      var e = h(4)
      t = 0
      while (t < 80) {
        val (f, k) =
          if (t < 20) ((b & c) | (~b & d), 0x5a827999)
          else if (t < 40) (b ^ c ^ d, 0x6ed9eba1)
          else if (t < 60) ((b & c) | (b & d) | (c & d), 0x8f1bbcdc)
          else (b ^ c ^ d, 0xca62c1d6)
        val temp = Integer.rotateLeft(a, 5) + f + e + k + w(t)
        e = d
        d = c
        c = Integer.rotateLeft(b, 30)
        b = a
        a = temp
        t += 1
      }
      h(0) += a
      h(1) += b
      h(2) += c
      h(3) += d
      h(4) += e
      block += 64
    }
    bigEndianBytes(h)
  }

  private val firstPrimes: Array[Int] = {
    val found = Array.newBuilder[Int]
    var n     = 2
    var count = 0
    while (count < 64) {
      if ((2 until n).forall(n % _ != 0)) { found += n; count += 1 }
      n += 1
    }
    found.result()
  }

  private def fraction(x: Double): Int =
    ((x - math.floor(x)) * 4294967296.0).toLong.toInt

  // SHA-256 (FIPS 180-4 §4.2.2, §5.3.3): the constants are the fractional parts
  // of the cube roots of the first 64 primes, the start of the square roots of
  // the first 8.
  private val sha256Constants: Array[Int] =
    firstPrimes.map(p => fraction(math.cbrt(p.toDouble)))

  private def sha256(data: Array[Byte]): Array[Byte] = {
    val message = padded(data, bigEndian = true)
    val h       = firstPrimes.take(8).map(p => fraction(math.sqrt(p.toDouble)))
    val w       = new Array[Int](64)
    var block   = 0
    while (block < message.length) {
      var t = 0
      while (t < 16) { w(t) = bigEndianInt(message, block + 4 * t); t += 1 }
      while (t < 64) {
        val s0 = Integer.rotateRight(w(t - 15), 7) ^ Integer.rotateRight(
          w(t - 15),
          18
        ) ^ (w(t - 15) >>> 3)
        val s1 = Integer.rotateRight(w(t - 2), 17) ^ Integer.rotateRight(
          w(t - 2),
          19
        ) ^ (w(t - 2) >>> 10)
        w(t) = w(t - 16) + s0 + w(t - 7) + s1
        t += 1
      }
      var a  = h(0)
      var b  = h(1)
      var c  = h(2)
      var d  = h(3)
      var e  = h(4)
      var f  = h(5)
      var g  = h(6)
      var hh = h(7)
      t = 0
      while (t < 64) {
        val s1 =
          Integer.rotateRight(e, 6) ^ Integer.rotateRight(e, 11) ^ Integer
            .rotateRight(e, 25)
        val ch    = (e & f) ^ (~e & g)
        val temp1 = hh + s1 + ch + sha256Constants(t) + w(t)
        val s0    =
          Integer.rotateRight(a, 2) ^ Integer.rotateRight(a, 13) ^ Integer
            .rotateRight(a, 22)
        val maj   = (a & b) ^ (a & c) ^ (b & c)
        val temp2 = s0 + maj
        hh = g
        g = f
        f = e
        e = d + temp1
        d = c
        c = b
        b = a
        a = temp1 + temp2
        t += 1
      }
      h(0) += a
      h(1) += b
      h(2) += c
      h(3) += d
      h(4) += e
      h(5) += f
      h(6) += g
      h(7) += hh
      block += 64
    }
    bigEndianBytes(h)
  }
}
