package softphone4s.dns

import cats.effect.IO
import com.comcast.ip4s.*
import munit.CatsEffectSuite
import softphone4s.model.SoftphoneError

final class NativePlatformDnsSuite extends CatsEffectSuite {

  private val records = PlatformDns.configured[IO](DnsConfig())

  private def failsAsUnsupported(lookup: IO[Any]) =
    lookup.attempt.map {
      case Left(_: SoftphoneError.HostResolutionFailed) => true
      case _                                            => false
    }

  test("SRV records are not looked up, and it says so") {
    records
      .flatMap(r => failsAsUnsupported(r.srv("_sip._udp.example.com.")))
      .assert
  }

  test("NAPTR records are not looked up, and it says so") {
    records.flatMap(r => failsAsUnsupported(r.naptr("example.com"))).assert
  }

  test("an address is its own answer") {
    records
      .flatMap(_.addresses(ip"127.0.0.1"))
      .assertEquals(List(ip"127.0.0.1"))
  }

  test("localhost resolves to a loopback address") {
    records
      .flatMap(_.addresses(host"localhost"))
      .map(_.exists(_.isLoopback))
      .assert
  }
}
