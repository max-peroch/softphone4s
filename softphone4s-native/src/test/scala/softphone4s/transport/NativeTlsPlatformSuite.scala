package softphone4s.transport

import cats.effect.IO
import com.comcast.ip4s.*
import fs2.io.file.Path
import munit.CatsEffectSuite
import softphone4s.model.{Secret, SoftphoneError}

/** What the s2n-tls platform refuses, and the parameters it makes. */
final class NativeTlsPlatformSuite extends CatsEffectSuite {

  private val store =
    KeyStoreConfig(Path("/nonexistent.p12"), Secret("secret"))

  private def refused(config: TlsConfig, identity: Option[KeyStoreConfig]) =
    TlsPlatform
      .context[IO](config, identity)
      .use(_ => IO.unit)
      .attempt
      .map {
        case Left(_: SoftphoneError.TlsConfigurationInvalid) => true
        case _                                               => false
      }

  test("a trust store is refused: s2n trusts the roots of the system") {
    refused(TlsConfig(trustStore = Some(store)), None).assert
  }

  test("cipher suites are refused: s2n names policies, not Java suites") {
    refused(
      TlsConfig(cipherSuites = Some(List("TLS_AES_128_GCM_SHA256"))),
      None
    ).assert
  }

  test("a key store is refused, as a client certificate or as a server one") {
    refused(TlsConfig(), Some(store)).assert
  }

  test("a client with no key store and no trust store gets a context") {
    TlsPlatform
      .context[IO](TlsConfig(), None)
      .use(_ => IO.pure(true))
      .assert
  }

  test("TLS 1.3 as the oldest version gets a context too") {
    TlsPlatform
      .context[IO](TlsConfig(minVersion = TlsVersion.Tls13), None)
      .use(_ => IO.pure(true))
      .assert
  }

  test("the name of a host is sent as the server name, an address is not") {
    val config = TlsConfig()
    assertEquals(
      TlsPlatform
        .clientParameters(config, Some(host"sip.example.com"))
        .serverName,
      Some("sip.example.com")
    )
    assertEquals(
      TlsPlatform.clientParameters(config, Some(ip"192.0.2.1")).serverName,
      None
    )
    assertEquals(TlsPlatform.clientParameters(config, None).serverName, None)
  }

  test("the name is checked unless verification is switched off") {
    assert(
      TlsPlatform
        .clientParameters(TlsConfig(), Some(host"sip.example.com"))
        .verifyHostCallback
        .isEmpty
    )
    val skipped = TlsPlatform
      .clientParameters(
        TlsConfig(hostnameVerification = HostnameVerification.Skip),
        Some(host"sip.example.com")
      )
      .verifyHostCallback
    assertEquals(
      skipped.map(_("other.example.org").unsafeRunSync()),
      Some(true)
    )
  }
}
