package softphone4s.runtime

/** AES encryption (FIPS 197), for 128, 192 and 256-bit keys. */
private[runtime] object Aes {

  /** The S-box (FIPS 197 §5.1.1): the inverse in GF(2^8), then the affine map.
    * Computed, not typed in, so that it has no digit to get wrong.
    */
  private val sbox: Array[Int] = {
    val inverse = new Array[Int](256)
    var a       = 1
    while (a < 256) {
      var b = 1
      while (b < 256) {
        if (multiply(a, b) == 1) inverse(a) = b
        b += 1
      }
      a += 1
    }
    Array.tabulate(256) { x =>
      val i              = inverse(x)
      def rotate(n: Int) = ((i << n) | (i >> (8 - n))) & 0xff
      (i ^ rotate(1) ^ rotate(2) ^ rotate(3) ^ rotate(4) ^ 0x63) & 0xff
    }
  }

  /** The product in GF(2^8) modulo x^8 + x^4 + x^3 + x + 1 (FIPS 197 §4.2). */
  private def multiply(a: Int, b: Int): Int = {
    var x      = a
    var y      = b
    var result = 0
    while (y != 0) {
      if ((y & 1) != 0) result ^= x
      x = ((x << 1) ^ (if ((x & 0x80) != 0) 0x11b else 0)) & 0xff
      y >>= 1
    }
    result
  }

  /** The round keys, as bytes, for a key of 16, 24 or 32 bytes (§5.2). */
  def expand(key: Array[Byte]): Option[Array[Byte]] = {
    val words = key.length / 4
    Option.when(key.length == 16 || key.length == 24 || key.length == 32) {
      val rounds = words + 6
      val total  = 4 * (rounds + 1)
      val w      = new Array[Int](total * 4) // total words, 4 bytes each
      System.arraycopy(key.map(b => b & 0xff), 0, w, 0, key.length)
      var rcon = 1
      var i    = words
      while (i < total) {
        val t = Array.tabulate(4)(j => w((i - 1) * 4 + j))
        if (i % words == 0) {
          val first = t(0)
          t(0) = sbox(t(1)) ^ rcon
          t(1) = sbox(t(2))
          t(2) = sbox(t(3))
          t(3) = sbox(first)
          rcon = multiply(rcon, 2)
        } else if (words > 6 && i % words == 4) {
          var j = 0
          while (j < 4) { t(j) = sbox(t(j)); j += 1 }
        }
        var j = 0
        while (j < 4) {
          w(i * 4 + j) = w((i - words) * 4 + j) ^ t(j)
          j += 1
        }
        i += 1
      }
      w.map(_.toByte)
    }
  }

  /** Encrypts the block of 16 bytes of `in` at `at`, into `out` at the same
    * place (§5.1).
    */
  def encryptBlock(
      roundKeys: Array[Byte],
      in: Array[Byte],
      at: Int,
      out: Array[Byte]
  ): Unit = {
    val rounds = roundKeys.length / 16 - 1
    val s      = new Array[Int](16)
    var i      = 0
    while (i < 16) { s(i) = (in(at + i) ^ roundKeys(i)) & 0xff; i += 1 }
    var round = 1
    while (round <= rounds) {
      // SubBytes and ShiftRows: row r of the state is rotated left by r.
      val t = new Array[Int](16)
      var c = 0
      while (c < 4) {
        var r = 0
        while (r < 4) {
          t(4 * c + r) = sbox(s(4 * ((c + r) % 4) + r))
          r += 1
        }
        c += 1
      }
      if (round < rounds) {
        // MixColumns (§5.1.3)
        c = 0
        while (c < 4) {
          val a0 = t(4 * c)
          val a1 = t(4 * c + 1)
          val a2 = t(4 * c + 2)
          val a3 = t(4 * c + 3)
          t(4 * c) = multiply(a0, 2) ^ multiply(a1, 3) ^ a2 ^ a3
          t(4 * c + 1) = a0 ^ multiply(a1, 2) ^ multiply(a2, 3) ^ a3
          t(4 * c + 2) = a0 ^ a1 ^ multiply(a2, 2) ^ multiply(a3, 3)
          t(4 * c + 3) = multiply(a0, 3) ^ a1 ^ a2 ^ multiply(a3, 2)
          c += 1
        }
      }
      i = 0
      while (i < 16) {
        s(i) = (t(i) ^ roundKeys(round * 16 + i)) & 0xff
        i += 1
      }
      round += 1
    }
    i = 0
    while (i < 16) { out(at + i) = s(i).toByte; i += 1 }
  }
}
