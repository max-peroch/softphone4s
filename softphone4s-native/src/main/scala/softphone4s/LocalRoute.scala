package softphone4s

import cats.effect.Async
import cats.syntax.all.*
import com.comcast.ip4s.{IpAddress, Ipv4Address, SocketAddress}

import scala.scalanative.posix.arpa.inet.{htons, inet_ntop, inet_pton}
import scala.scalanative.posix.netinet.in.*
import scala.scalanative.posix.netinet.inOps.*
import scala.scalanative.posix.sys.socket.{
  AF_INET,
  SOCK_DGRAM,
  connect,
  getsockname,
  sockaddr,
  socket,
  socklen_t
}
import scala.scalanative.posix.unistd.close
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

/** The address the OS would send from to reach a remote host. */
private[softphone4s] object LocalRoute {

  /** Connecting a UDP socket only picks the route; nothing is sent. This is
    * `connect` and `getsockname` of POSIX (the same as the JVM and Node do
    * below their sockets). The SDP advertises IN IP4, so only an IPv4 remote
    * has an answer: for an IPv6 one it is none.
    */
  def towards[F[_]: Async](
      remote: SocketAddress[IpAddress]
  ): F[Option[IpAddress]] =
    remote.host.asIpv4 match {
      case None       => Async[F].pure(None)
      case Some(host) =>
        Async[F]
          .blocking(route(host.toString, remote.port.value))
          .map(_.flatMap(text => Ipv4Address.fromString(text)))
          .map(_.filterNot(_.toString == "0.0.0.0").map(a => a: IpAddress))
    }

  /** The local address of an IPv4 text, as text; none when the socket, the
    * connect or the address fails (no route).
    */
  private def route(host: String, port: Int): Option[String] =
    Zone.acquire { implicit zone =>
      val fd = socket(AF_INET, SOCK_DGRAM, 0)
      if (fd < 0) None
      else {
        val remote = alloc[sockaddr_in]()
        val local  = alloc[sockaddr_in]()
        val size   = alloc[socklen_t]()
        // The whole struct is zero, so the padding is too.
        val zero = remote.asInstanceOf[Ptr[Byte]]
        var i    = 0 // marked hot loop: clearing a struct
        while (i < sizeof[sockaddr_in].toInt) { zero(i) = 0.toByte; i += 1 }
        remote.sin_family = AF_INET.toUShort
        remote.sin_port = htons(port.toUShort)
        val parsed = inet_pton(AF_INET, toCString(host), remote.at3.at1)
        val result =
          if (parsed != 1) None
          else if (
            connect(
              fd,
              remote.asInstanceOf[Ptr[sockaddr]],
              sizeof[sockaddr_in].toUInt
            ) != 0
          ) None
          else {
            !size = sizeof[sockaddr_in].toUInt
            if (getsockname(fd, local.asInstanceOf[Ptr[sockaddr]], size) != 0)
              None
            else {
              val buffer = alloc[Byte](16)
              Option(inet_ntop(AF_INET, local.at3.at1, buffer, 16.toUInt))
                .map(fromCString(_))
            }
          }
        close(fd)
        result
      }
    }
}
