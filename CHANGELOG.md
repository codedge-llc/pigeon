# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## Unreleased

**Added**

- `:proxy` and `:proxy_headers` options for APNS, FCM, and ADM dispatchers, to
  connect through an HTTP proxy. Requires Mint `1.10` or later.

## v2.1.0 - 2026-09-08

**Added**

- Dispatchers reconnect on their own when a connection drops. ([#299](https://github.com/codedge-llc/pigeon/issues/299), [#300](https://github.com/codedge-llc/pigeon/pull/300), [#311](https://github.com/codedge-llc/pigeon/pull/311))
- `:not_connected` push response. You get it when the dispatcher has no connection
  at the moment you push. The push was never sent, so it is safe to send again.
  `:timeout` still means the push went out but the connection dropped before a reply
  came back. ([#311](https://github.com/codedge-llc/pigeon/pull/311))
- FCM connections stay alive with periodic pings, the same way APNS connections
  already did. Tune it with the new `:ping_period` option. ([#311](https://github.com/codedge-llc/pigeon/pull/311))
- `{:fid, "..."}` FCM target for Firebase Installation IDs. Google has deprecated
  registration tokens in favor of FIDs. ([#304](https://github.com/codedge-llc/pigeon/pull/304))
- `:unauthenticated` FCM error response when FCM rejects the service account itself.
  Before, a bad or expired service account came back as `:unknown_error`. ([#312](https://github.com/codedge-llc/pigeon/pull/312))
- `:bad_environment_key_id_in_token` and `:unrelated_key_id_in_token` APNS error
  responses, matching the two token authentication reasons Apple added. ([#312](https://github.com/codedge-llc/pigeon/pull/312))

**Changed**

- Use Mint for all HTTP/1 and HTTP/2 connections. This replaces the use of `:httpoison`
  and `:kadabra`. ([#296](https://github.com/codedge-llc/pigeon/pull/296))
- Dispatchers now connect in the background after they start. If the push service is
  unreachable, the dispatcher logs an error and keeps retrying instead of taking your
  app down with it. ([#295](https://github.com/codedge-llc/pigeon/issues/295), [#309](https://github.com/codedge-llc/pigeon/pull/309), [#311](https://github.com/codedge-llc/pigeon/pull/311))
- Minimum supported Elixir version is now `1.16`. Pigeon supports every Elixir version
  that still receives security patches, and the minimum moves forward as Elixir drops
  older branches. ([#310](https://github.com/codedge-llc/pigeon/pull/310))

**Removed**

- Unpublished v1 guides in `docs/`. The `Pigeon.ADM`, `Pigeon.APNS`, and `Pigeon.FCM`
  module docs cover v2 setup. The v1 guides remain on the `v1.6` branch. ([#310](https://github.com/codedge-llc/pigeon/pull/310))
- Stale `:httpoison` and `:kadabra` entries in `mix.lock`. ([#305](https://github.com/codedge-llc/pigeon/pull/305))

**Fixed**

- ADM no longer crashes the dispatcher when it cannot refresh its access token. The
  push gets a `:not_connected` response instead. ([#311](https://github.com/codedge-llc/pigeon/pull/311))
- Redact PKCS#8 private keys in APNS config errors. ([#301](https://github.com/codedge-llc/pigeon/pull/301))
- Return `:permission_denied` FCM error response if missing privileges. ([#290](https://github.com/codedge-llc/pigeon/pull/290))
- Better handling of FCM errors with multiple details. ([#293](https://github.com/codedge-llc/pigeon/pull/293))
- Minor documentation and typespec fixes. ([#294](https://github.com/codedge-llc/pigeon/pull/294), [#297](https://github.com/codedge-llc/pigeon/pull/297))

## v2.0.1 - 2024-12-28

**Changed**

- Moved older CHANGELOG release notes to their appropriate major version release branches. ([#283](https://github.com/codedge-llc/pigeon/pull/283),
  [#284](https://github.com/codedge-llc/pigeon/pull/284), [#285](https://github.com/codedge-llc/pigeon/pull/285))

**Fixed**

- Elixir 1.18 compilation warnings. ([#281](https://github.com/codedge-llc/pigeon/pull/281))

## v2.0.0 - 2024-12-09

No additional changes since v2.0.0-rc.3. Stable release.

## v2.0.0-rc.3 - 2024-09-10

### Breaking Changes

- `Pigeon.LegacyFCM` has been removed entirely and migrated to [pigeon_legacy_fcm](https://github.com/codedge-llc/pigeon-legacy-fcm) package.
- FCM `service_account_json` config option has been removed and replaced with `:auth`, a [Goth](https://github.com/peburrows/goth) configuration.
  See `Pigeon.FCM` documentation for setup and [#235](https://github.com/codedge-llc/pigeon/pull/235) for more details.

**Changed**

- Bump `goth` dependency to `~> 1.4.3`. ([#252](https://github.com/codedge-llc/pigeon/pull/252))

**Fixed**

- `DispatcherWorker` missing a clause for `{:stop, reason}` in the handle_info function.

## v2.0.0-rc.2 - 2024-01-17

**Fixed**

- Resolve APNS `:too_many_provider_token_updates` by moving token generation into
  `APNS.Token` ([#227](https://github.com/codedge-llc/pigeon/pull/227)).
- Support HTTPoison 2.0. ([#236](https://github.com/codedge-llc/pigeon/pull/236))
- Improve handling of FCM error responses. ([#245](https://github.com/codedge-llc/pigeon/pull/245))
- Fix `DispatcherWorker` missing a clause for `{:stop, reason}` in the init function.
- `APNS.Config` keys now decode properly for PEMs generated with OpenSSL 3. ([#248](https://github.com/codedge-llc/pigeon/pull/248))
- Add `ExpiredToken` as APNS error response. ([#240](https://github.com/codedge-llc/pigeon/pull/240))
- Better handling of APNS token lifecycle between `:dev`/`:prod` environments with the same key identifier. ([#239](https://github.com/codedge-llc/pigeon/pull/239))

## v2.0.0-rc.1 - 2022-06-30

**Fixed**

- Reset stream ID when connection is closed. ([#216](https://github.com/codedge-llc/pigeon/pull/217))

**Changed**

- Bump `goth` dependency to `~> 1.3.0`. ([#224](https://github.com/codedge-llc/pigeon/pull/224))
- Bump minimum supported Elixir version to `1.7`.

## v2.0.0-rc.0 - 2021-07-05

**Changed**

- Default JSON library set to Jason.
  ([#182](https://github.com/codedge-llc/pigeon/pull/182))
- Pigeon application module moved from `Pigeon` to `Pigeon.Application`.
  ([#183](https://github.com/codedge-llc/pigeon/pull/183))
- Kadabra bumped to v0.5.0, and now a required dependency.
  ([#184](https://github.com/codedge-llc/pigeon/pull/184))
- Sending a list of pushes synchronously now actually sends them one at a time. For production
  workloads, using the async `:on_response` callback is strongly suggested.

**Fixed**

- Removed Elixir 1.11 compile warnings.
  ([#184](https://github.com/codedge-llc/pigeon/pull/184))

**Removed**

- `:certfile` and `:keyfile` are no longer valid options for APNS configurations.
  Instead, read the file before loading (e.g. `cert: File.read!("cert.pem")`)
  ([#183](https://github.com/codedge-llc/pigeon/pull/183))
- `:debug_log` removed.

## Previous versions

- See the CHANGELOG.md [in the v1.6 branch](https://github.com/codedge-llc/pigeon/blob/v1.6/CHANGELOG.md)
