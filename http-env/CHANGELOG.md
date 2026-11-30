# Changelog

## [0.0.0.0] - 2026-11-30

### Added

* `Network.HTTP.Env`: one env per outbound HTTP dependency, holding its
  retries, circuit breaker, failure budget, request limiter and log policy,
  with `httpCall` to call through it.
* `Network.HTTP.Env.Servant`: the same layers for servant-client, with
  `callClient` and `callStreamingClient`.
* Retries with a capped full-jitter backoff, sent again only for an idempotent
  method, an `Idempotency-Key` header or a request that never left, unless a
  call says it may be repeated.
* A circuit breaker that opens after consecutive failed requests, and a
  failure budget that reports a dependency as unwell without stopping any
  request.
* Spent quotas told apart from other failures, read from the `X-RateLimit-*`,
  `RateLimit-Reset` or structured `RateLimit` headers, off by default.
* Request limiters, and one per key that can be repaced at the rate a
  dependency reports.
* Reports of the breaker and the budget, and a Prometheus gauge of them.
* Scrubbed logs and errors: credentials in headers, cookies and query
  parameters are redacted.
* Settings for opt-env-conf: a global block with defaults, and a block of
  overrides per dependency.
