package softphone4s.dns

import cats.effect.Async
import cats.syntax.all.*
import com.comcast.ip4s.{Dns, Host, IpAddress}
import softphone4s.model.SoftphoneError

import scala.annotation.unused

/** The DNS the platform has. On Scala Native there is the resolver of the
  * system for addresses (`getaddrinfo`, through ip4s), and nothing for SRV or
  * NAPTR records: the system resolver gives no call for them, and a client of
  * our own is not written. Asking for either fails with
  * [[softphone4s.model.SoftphoneError.HostResolutionFailed]], which says so.
  * `config` is not used: the servers are the system's.
  */
private[softphone4s] object PlatformDns {

  /** The system's resolver. */
  def configured[F[_]: Async](@unused config: DnsConfig): F[DnsRecords[F]] =
    Async[F].pure(new Records[F])

  private final class Records[F[_]: Async] extends DnsRecords[F] {

    private def unsupported[A](name: String, kind: String): F[A] =
      Async[F].raiseError(
        SoftphoneError.HostResolutionFailed(
          s"$name: $kind records are not looked up on Scala Native"
        )
      )

    def srv(name: String): F[List[SrvRecord]] = unsupported(name, "SRV")

    def naptr(domain: String): F[List[NaptrRecord]] =
      unsupported(domain, "NAPTR")

    def addresses(host: Host): F[List[IpAddress]] =
      host.resolveAll[F](using Dns.forAsync[F], Async[F]).handleError(_ => Nil)
  }
}
