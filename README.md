# http-env

Call each outbound HTTP dependency through one env that holds its retries,
circuit breaker, failure budget, rate limiting and log policy.

**Status: not released yet.**

## Features

* One env per dependency, for http-client, servant-client or any other client.
* One fault classification: a connection failure, a timeout or a 5xx is a
  fault, and decides what is retried and counted.
* Retries with a capped full-jitter backoff, using the retry package, that stop
  once the breaker opens. A request is sent again only when that is safe: its
  method is idempotent, it carries an `Idempotency-Key`, it never left, or the
  call says so.
* A circuit breaker that opens after consecutive failed requests, fails fast
  for a cooldown, and lets a single probe through.
* A failure budget that reports a dependency as unwell once enough requests
  fail within a window, without stopping any.
* Optional rate limiting: a request limiter per env, a limiter per key that can
  be repaced at the rate the dependency reports, and a spent quota read from
  the headers convention the dependency uses, off by default.
* Runtime reports of the breaker and the budget, and Prometheus metrics
  under labels the application gives.
* Logs and errors that are safe to keep: credentials in headers, cookies and
  query parameters are redacted, response bodies are cut short in logs, and a
  body that could not be read is withheld from them.
* Settings as plain data: a global block with defaults and a block per
  dependency, parsed with opt-env-conf.
