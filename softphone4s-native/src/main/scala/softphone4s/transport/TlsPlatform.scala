package softphone4s.transport

import cats.effect.{Async, Resource, SyncIO}
import cats.syntax.all.*
import com.comcast.ip4s.{Host, Hostname, IDN, IpAddress}
import fs2.io.net.Network
import fs2.io.net.tls.{S2nConfig, TLSContext, TLSParameters, TLSSocket}
import softphone4s.model.SoftphoneError

import scala.annotation.unused

/** What `TlsTransport` needs of the TLS of the platform: here s2n-tls, through
  * fs2-io on Scala Native.
  *
  * What s2n cannot do here, and what is not done:
  *   - a key store: s2n reads PEM, and `KeyStoreConfig` names a PKCS12 or JKS
  *     file. So a `clientCertificate` or a `serverCertificate` is refused: on
  *     Native a client has no certificate to show, and it cannot listen for
  *     TLS;
  *   - a trust store, for the same reason: it trusts the roots of the system;
  *   - `cipherSuites`, which s2n names by policy, not as Java does;
  *   - the names in the certificate of the other end: `identitiesOf` is empty,
  *     so a connection serves only the host it was opened for.
  *
  * The version is a policy of s2n (its usage guide, chapter 6): `default_tls13`
  * allows TLS 1.2 and 1.3, and `20200207` allows 1.3 only. I did not check that
  * the s2n that fs2-io links has them.
  */
private[transport] object TlsPlatform {

  /** The context that shows `identity`, released with the resource. Fails with
    * [[softphone4s.model.SoftphoneError.TlsConfigurationInvalid]] if the
    * configuration asks for what s2n cannot do here.
    */
  def context[F[_]: Async: Network](
      config: TlsConfig,
      identity: Option[KeyStoreConfig]
  ): Resource[F, TLSContext[F]] =
    for {
      _   <- Resource.eval(Async[F].fromEither(supported(config, identity)))
      s2n <- S2nConfig.builder
        .withCipherPreferences(config.minVersion match {
          case TlsVersion.Tls12 => "default_tls13"
          case TlsVersion.Tls13 => "20200207"
        })
        .build[F]
        .adaptError { case error =>
          SoftphoneError.TlsConfigurationInvalid(
            String.valueOf(error.getMessage)
          )
        }
    } yield Network[F].tlsContext.fromS2nConfig(s2n)

  private def supported(
      config: TlsConfig,
      identity: Option[KeyStoreConfig]
  ): Either[SoftphoneError.TlsConfigurationInvalid, Unit] =
    Either.cond(
      config.trustStore.isEmpty,
      (),
      SoftphoneError.TlsConfigurationInvalid(
        "a trust store is not supported on Scala Native: it trusts the system's roots"
      )
    ) *> Either.cond(
      config.cipherSuites.isEmpty,
      (),
      SoftphoneError.TlsConfigurationInvalid(
        "cipher suites cannot be chosen on Scala Native"
      )
    ) *> Either.cond(
      identity.isEmpty,
      (),
      SoftphoneError.TlsConfigurationInvalid(
        "a key store cannot be read on Scala Native: s2n takes PEM, so there is no certificate to show"
      )
    )

  /** The parameters of a connection we open to the host a message is for. */
  def clientParameters(
      config: TlsConfig,
      name: Option[Host]
  ): TLSParameters =
    TLSParameters(
      // A literal IP address is not a name SNI can carry (RFC 6066).
      serverName = name.flatMap {
        case host: Hostname => Some(host.toString)
        case host: IDN      => Some(host.hostname.toString)
        case _: IpAddress   => None
      },
      // Without a callback s2n checks the name; the chain is checked either way.
      verifyHostCallback = Option.when(
        config.hostnameVerification == HostnameVerification.Skip
      )((_: String) => SyncIO.pure(true))
    )

  /** The parameters of a connection we accept. A server is refused above, so
    * these are never used; they are the defaults.
    */
  def serverParameters(@unused config: TlsConfig): TLSParameters =
    TLSParameters.Default

  /** The handshake is made when the socket is built. */
  def handshaken[F[_]: Async](@unused tls: TLSSocket[F]): F[Unit] =
    Async[F].unit

  /** Nothing: the names in the certificate are not read here. */
  def identitiesOf[F[_]: Async](@unused tls: TLSSocket[F]): F[List[Host]] =
    Async[F].pure(Nil)
}
