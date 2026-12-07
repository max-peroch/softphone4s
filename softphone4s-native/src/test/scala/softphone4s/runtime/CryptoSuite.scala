package softphone4s.runtime

import java.nio.charset.StandardCharsets.UTF_8
import java.util.HexFormat

/** The Scala Native `Crypto` against the published vectors: FIPS 197 appendix C
  * for AES (the same values `javax.crypto` gives), RFC 2202 for HMAC-SHA1.
  */
final class CryptoSuite extends munit.FunSuite {

  private val hex = HexFormat.of()

  private def counting(n: Int): Array[Byte] =
    Array.tabulate(n)(_.toByte)

  private val plain: Array[Byte] =
    Array.tabulate(16)(i => (i * 0x11).toByte)

  List(
    16 -> "69c4e0d86a7b0430d8cdb78070b4c55a",
    24 -> "dda97ca4864cdfe06eaf70a0ec0d7191",
    32 -> "8ea2b7ca516745bfeafc49904b496089"
  ).foreach { (size, expected) =>
    test(s"AES with a key of $size bytes (FIPS 197 appendix C)") {
      assertEquals(
        hex.formatHex(Crypto.aesEcb(counting(size), plain)),
        expected
      )
    }
  }

  test("AES encrypts each block alone, with no chaining") {
    val twice = Crypto.aesEcb(counting(16), plain ++ plain)
    assertEquals(
      hex.formatHex(twice),
      "69c4e0d86a7b0430d8cdb78070b4c55a" * 2
    )
  }

  test("AES gives nothing for a key of another size") {
    assertEquals(Crypto.aesEcb(counting(15), plain).length, 0)
  }

  private def hmac(key: Array[Byte], text: String): String =
    hex.formatHex(Crypto.hmacSha1(key, text.getBytes(UTF_8)))

  test("HMAC-SHA1, RFC 2202 case 1") {
    assertEquals(
      hmac(Array.fill(20)(0x0b.toByte), "Hi There"),
      "b617318655057264e28bc0b6fb378c8ef146be00"
    )
  }

  test("HMAC-SHA1, RFC 2202 case 2") {
    assertEquals(
      hmac("Jefe".getBytes(UTF_8), "what do ya want for nothing?"),
      "effcdf6ae5eb2fa2d27416d5f184df9c259a7c79"
    )
  }

  test("HMAC-SHA1, RFC 2202 case 6: a key longer than a block is hashed") {
    assertEquals(
      hmac(
        Array.fill(80)(0xaa.toByte),
        "Test Using Larger Than Block-Size Key - Hash Key First"
      ),
      "aa4ae5e15272d00e95705637ce8a3b55ed402112"
    )
  }

  test("digests of the empty text (RFC 1321 §A.5, FIPS 180 SHA-256)") {
    assertEquals(
      hex.formatHex(Crypto.digest("MD5", "")),
      "d41d8cd98f00b204e9800998ecf8427e"
    )
    assertEquals(
      hex.formatHex(Crypto.digest("SHA-256", "")),
      "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
    )
  }

  test(
    "MD5, SHA-1 and SHA-256 of 'abc' (RFC 1321 §A.5, FIPS 180-4 appendix B)"
  ) {
    assertEquals(
      hex.formatHex(Crypto.digest("MD5", "abc")),
      "900150983cd24fb0d6963f7d28e17f72"
    )
    assertEquals(
      hex.formatHex(Crypto.digest("SHA-1", "abc")),
      "a9993e364706816aba3e25717850c26c9cd0d89d"
    )
    assertEquals(
      hex.formatHex(Crypto.digest("SHA-256", "abc")),
      "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    )
  }

  test("digests of a text of several blocks") {
    // Values from java.security.MessageDigest on the JVM.
    val text = "a" * 1000
    assertEquals(
      hex.formatHex(Crypto.digest("MD5", text)),
      "cabe45dcc9ae5b66ba86600cca6b8ba8"
    )
    assertEquals(
      hex.formatHex(Crypto.digest("SHA-1", text)),
      "291e9a6c66994949b57ba5e650361e98fc36b1ba"
    )
    assertEquals(
      hex.formatHex(Crypto.digest("SHA-256", text)),
      "41edece42d63e8d9bf515a9ba6932e1c20cbc9f5a5d134645adb5db1b9737ea3"
    )
  }

  test("a digest by a name it does not know is empty") {
    assertEquals(Crypto.digest("SHA-3", "abc").length, 0)
  }

  test("equal tells a difference at any place, and a different length") {
    val a = counting(8)
    assert(Crypto.equal(a, a.clone()))
    (0 until 8).foreach { i =>
      val b = a.clone()
      b(i) = (b(i) ^ 1).toByte
      assert(!Crypto.equal(a, b), s"difference at $i")
    }
    assert(!Crypto.equal(a, counting(7)))
  }

  test("randomBytes gives the size asked, and not the same twice") {
    assertEquals(Crypto.randomBytes(12).length, 12)
    assertEquals(Crypto.randomBytes(0).length, 0)
    assertNotEquals(
      hex.formatHex(Crypto.randomBytes(16)),
      hex.formatHex(Crypto.randomBytes(16))
    )
  }
}
