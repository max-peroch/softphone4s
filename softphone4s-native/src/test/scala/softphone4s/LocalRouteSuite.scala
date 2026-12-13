package softphone4s

import cats.effect.IO
import com.comcast.ip4s.*
import munit.CatsEffectSuite

final class LocalRouteSuite extends CatsEffectSuite {

  test("the route to the loopback address comes from the loopback address") {
    LocalRoute
      .towards[IO](SocketAddress(ip"127.0.0.1", port"5060"))
      .assertEquals(Some(ip"127.0.0.1"))
  }

  test("an IPv6 remote has no answer, as the SDP advertises IN IP4") {
    LocalRoute
      .towards[IO](SocketAddress(ip"::1", port"5060"))
      .assertEquals(None)
  }

  test("nothing is sent: the remote needs no one to listen") {
    LocalRoute
      .towards[IO](SocketAddress(ip"127.0.0.1", port"9"))
      .map(_.isDefined)
      .assert
  }

  test("the route to another host gives our address, not the host's") {
    val remote = ip"192.0.2.1" // TEST-NET-1 (RFC 5737): never answers
    LocalRoute.towards[IO](SocketAddress(remote, port"5060")).map {
      case None        => assume(false, "this machine has no route to it")
      case Some(local) =>
        assertNotEquals(local, remote)
        assert(local != ip"0.0.0.0")
    }
  }
}
