# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).
Before 1.0 a release may break compatibility; [MIGRATION.md](MIGRATION.md) says
what to change when it does.

## [Unreleased]

### Added

- `softphone4s-pureconfig`, a module with `PureConfigReaders`: the pureconfig
  readers of `SoftphoneConfig` and its parts, now apart from `softphone4s`.
- `SoftphoneDemo`, an AWT softphone in `softphone4s-demo`.

### Fixed

- Digest authentication built its hex digits with `"%02x".format(byte)`, which
  Scala.js renders as 8 digits for a negative byte. It does not affect the JVM.
- A registration's metrics could miss its first states (the initial
  `Unregistered`, or `Registering`): the observer subscribed to the state after
  registering had begun. `Registration.resource` now takes a `watch` resource,
  acquired before it begins, and the observer returns once it follows the
  state.

### Changed

- **Breaking.** `softphone4s`, `softphone4s-pureconfig` and `softphone4s-otel4s`
  are compiled with `-release 22`, not 17, so they need Java 22 or later (see
  [MIGRATION.md](MIGRATION.md)). CI tests on 22 and 25, and runs the Opus tests
  on both.
- **Breaking.** `softphone4s` no longer depends on pureconfig, and its types no
  longer carry a `ConfigReader`. To read a configuration file, add
  `softphone4s-pureconfig` and `import softphone4s.config.PureConfigReaders.given`
  (see [MIGRATION.md](MIGRATION.md)). pureconfig has no Scala.js or Scala Native
  build, so this is a step to publishing for them.
- **Breaking.** `SoftphoneStreaming.resource` and `resourceWith` take a
  `sound4s.AudioFormat` where they took a `javax.sound.sampled.AudioFormat`,
  which Scala.js does not have. `softphone4s` depends on sound4s 0.4.0 for it
  (see [MIGRATION.md](MIGRATION.md)).
- **Breaking.** `KeyStoreConfig.path` is an `fs2.io.file.Path`, not a
  `java.nio.file.Path`, which Scala.js has no way to make. Use
  `Path.fromNioPath(path)` to convert (see [MIGRATION.md](MIGRATION.md)). A
  configuration file is read as before.
- The sources of `softphone4s` are in `softphone4s/shared`, `softphone4s/jvm` and
  `softphone4s/js`, for a build on Scala.js (Node) that is not published yet.
  The JVM artifact is the same.
  `softphone4s.config.NetworkReaders` is gone with it.
- The demo's `Demo` is now `OutboundCallDemo`; run it with
  `softphone4sDemo/run`.

## [0.2.0] - 2026-11-04

### Added

- **Signalling.** Registration with automatic refresh; incoming calls
  (`phone.incoming`, with `accept`, `reject`, `ringing`); hold and `UPDATE`;
  early media on outgoing calls; forking; several accounts on one phone (`callAs`, `registerAs`).
  SIP over UDP, TCP and TLS, with RFC 3263 resolution (NAPTR, SRV, A/AAAA) and
  failover to the next target; a request too big for UDP goes over TCP.
- **NAT.** `rport`, keep-alives, STUN on the SIP socket and, for each call, on
  the RTP port (so the SDP advertises the mapping the NAT gives it, port
  included), RTP latching.
- **Media.** SDP offer/answer; G.711 (`PCMU`, `PCMA`) and G.722, and Opus in the
  new `softphone4s-opus` module (libopus through the Foreign Function & Memory
  API, Java 22 and later); RTCP; an adaptive jitter buffer with concealment;
  SRTP and SRTCP with SDES; a pool of RTP ports.
- **Messaging, subscriptions and publication.** `MESSAGE` (RFC 3428),
  `SUBSCRIBE`/`NOTIFY` (RFC 6665) with the `message-summary`, `presence` (PIDF)
  and `dialog` (RFC 4235, with `DialogInfo.track` for partial notifications)
  event packages, and `PUBLISH` (RFC 3903); presence carries the activities of
  rich presence (RFC 4480: Busy, Away, On the phone), read and published, as `phone.messages`,
  `phone.subscriptions` and `phone.publications`, each with a traced decorator in
  `softphone4s-otel4s`.
- **Observability.** A `Metrics[F]` hook (calls, registrations, SIP
  retransmissions and timeouts, what the jitter buffer did) with
  `OtelMetrics` in `softphone4s-otel4s`; a `TransactionTracing[F]` hook with
  `OtelTransactionTracing`, one span per SIP transaction from the request to the
  final answer; log lines carry named fields
  (`call-id`, `direction`, `account`, `branch`, `method`...), documented in
  `LogFields`. A hook that takes longer than 50 ms (`Metrics.HookBudget`) is
  cancelled and logged, since hooks run where something else is waiting, and a
  transaction still open when the phone is released has its span ended as
  `abandoned`.
- **Tests and tools.** Fuzzing of every decoder and hostile-input suites; two
  softphones calling each other over real UDP, including through a relay that
  loses, repeats and reorders SIP messages; interop tests against Asterisk 20 in
  a container (`softphone4s-interop`); a load and soak program
  (`softphone4s-bench`: it can hold calls open without audio, `silent`, and
  splits the CPU into Java threads and the JVM's own) and a JMH benchmark of each
  stage of the packet path. The README says how to size the compute pool for many
  calls (`Running many calls`): the physical cores took 100 calls from 4.9 to 2.9
  Java cores on the machine measured.
- A binary-compatibility report against the last release (`mimaReportBinaryIssues`).

### Changed

- **Breaking:** `SoftphoneConfig` uses `User`, `Secret` and `Host` where it used
  strings, is `final`, and has many new fields; see [MIGRATION.md](MIGRATION.md).
- **Breaking:** `Softphone` and `Call` have more members.
- **Breaking:** `SoftphoneError.RtpPortExhausted(port)` is now
  `RtpPortsExhausted(first, last)`, and `SoftphoneError` has many more cases.
- A call that is up costs less when nobody is speaking, and about half the
  allocation when somebody is: the jitter-buffer playout is a loop of effects that
  makes a frame every 20 ms, not a merge of a tick stream and a packet stream
  (`JitterPlayout.run` replaces the stream-returning `JitterPlayout.apply`).
  One process now holds about 100 calls with all the audio arriving, where it held
  about 40.
- Timers, durations and sizes in the configuration are typed (`Attempts`,
  `ByteLimit`, `MaxConnections`, and `PositiveDuration` for every timeout, wait
  and period); a value below one, or a duration of zero or less, is a load error.
  Before, `refresh = 0` made the STUN refresh a hot loop and `register-expires = 0`
  removed the registration. **Breaking:** see [MIGRATION.md](MIGRATION.md).
  `StunClient.bindingRequest` takes `attempts: Attempts` rather than an `Int`.
- **Behaviour:** `Call.source` keeps only the latest 8 frames (160 ms) of what
  was heard, and drops the oldest when nobody reads. Before, it held 64 frames
  and made the call wait: a reader that started late, or that plays at its own
  pace as a speaker does, kept that backlog as a delay for the rest of the call
  (1.5 s measured over loopback with a reader 3 s late). A reader that stalls for
  more than 160 ms now loses audio instead of hearing it late.
- `softphone4s-otel4s` is built against OpenTelemetry Java 1.64.0, which otel4s
  1.1.0 needs.
- **Breaking:** `Softphone.call` and `callAs` take `extraHeaders:
  List[ExtensionHeader]`, not a `Map[String, List[String]]`: a header name is
  checked when the `FieldName` is made, so a bad one is not a call-time failure,
  and the same name may be given twice. `SoftphoneError.InvalidHeader` is gone;
  see [MIGRATION.md](MIGRATION.md).
- The removal of an old binding (after the Contact changed) is sent by the same
  code as MESSAGE, and counts `nc` per nonce as the registration does. Before, a
  challenge with a nonce the registration had used was answered with `nc=1`.
- The demo reads the number to call from `DEMO_CALL_TO` if it is set, and when
  there is no keyboard (standard input closed) it no longer hangs up at once.

### Fixed

- `NotifyState.parse` threw on a large `retry-after` (`IllegalArgumentException`
  from `FiniteDuration`). It reads digits only, and a value above 2^31-1 seconds
  is that value (RFC 6665 §4.1.3).

### Removed

- `SoftphoneError.InvalidHostname`: a host is validated when the configuration
  is built.
- `SoftphoneError.InvalidHeader`: see Changed.

### Security

- What comes off the network is bounded: stream framing is linear in the bytes
  read, a body for an event package is read up to 128 KiB, and every decoder
  answers any input with a value, in time that grows with the input.

## [0.1.0] - 2026-08-13

### Added

- `softphone4s` — outbound SIP calls (RFC 3261) over UDP: INVITE / ACK / BYE
  / CANCEL, Digest authentication (RFC 2617), RTP audio with the G.711
  μ-law codec, DTMF send/receive, and automatic DNS resolution for SIP
  destinations.
- `softphone4s-otel4s` — `TracedSoftphone` wrapper adding OpenTelemetry
  spans around call setup, media, and DTMF events.
- `softphone4s-demo` — runnable example app dialing a configured SIP
  destination.
- Logging via `org.typelevel.log4cats.Logger[F]`.

[Unreleased]: https://github.com/max-peroch/softphone4s/compare/v0.2.0...HEAD
[0.2.0]: https://github.com/max-peroch/softphone4s/compare/v0.1.0...v0.2.0
[0.1.0]: https://github.com/max-peroch/softphone4s/releases/tag/v0.1.0
