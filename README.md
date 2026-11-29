# http-env

Outbound HTTP to one dependency at a time: retries, a circuit breaker, a
failure budget, rate limiting and logs that are safe to keep, configured once
per process.

**Status: not ready yet.**

Whatever an application decides is a parameter: each breaker's name, each
dependency's backoff, the header and query parameter names its log policy adds,
the user agent, and the names its metrics are reported under.

## Features

- **One env per dependency.**
  An env holds its own manager, retry policy, circuit breaker, failure budget,
  rate limiter and log policy.
  It drives http-client (`HttpEnv`, `httpCall`), servant-client (`ClientEnv`,
  `callClient`), and any other client through `retryingWithCircuitBreaker`.
- **One fault classification.**
  A connection failure, a timeout or a 5xx is a fault; a 2xx or 4xx is not.
  The same classifier decides what is retried, what the breaker counts and
  what the failure budget counts.
- **Retries per request.**
  Only faults are retried, up to `attempts-per-request`, with full-jitter
  backoff chosen per dependency.
  Retrying stops as soon as the breaker opens, and the caller gets the
  dependency's own error.
- **A circuit breaker, to stop calling a dependency that is down.**
  It opens after `failure-threshold` consecutive failed requests, and any
  request that succeeds resets the count.
  It then fails fast for `reset-timeout` and lets a single probe through.
  The breaker decides whether a request is sent, and nothing else does.
- **A failure budget, to say a dependency is unwell before it is down.**
  It is exhausted while `failures` failed requests fall within `window`,
  whatever succeeded in between.
  A failure is forgotten only by ageing out of the window.
  The budget only reports: it never stops a request, and the breaker never
  reads it.
  It catches what the breaker cannot, such as a dependency that fails every
  other request and so never fails enough times in a row to trip it.
  How to combine the two when telling a person is the application's to
  decide.
- **Rate limiting.**
  An optional token limiter per env paces requests before they are sent, and
  keyed limiters pace each account at the rate the dependency reports.
  Off by default, an env reads a spent quota in the headers convention it is
  told to (`x-ratelimit`, `ratelimit-reset` or `ratelimit`) and returns it as
  its own error, with how long to wait, counting it against neither the breaker
  nor the budget.
- **Inspectable at runtime.**
  An env reports whether its breaker is closed, probing or rejecting, and how
  much of its failure budget is spent, for Prometheus metrics, under labels
  the application gives, and for notices shown to people.
  Opening is logged at error, closing at info.
- **Logs safe to keep.**
  Every failed attempt is logged at warn.
  Credentials in headers and query parameters are redacted by an opt-in
  policy with generic defaults that an application extends with its own
  names, and response bodies are cut short.
- **A shared TLS manager.**
- **Settings as plain data.**
  Every setting is printable, with no functions in it.
  Each dependency has its own block, with defaults chosen by the application,
  and a shared block can set defaults for all of them; a setting the operator
  wrote wins over one the application chose.
  The opt-env-conf parser of a block documents every field; a field a block
  leaves unset keeps what it would otherwise be.

## Testing

The breaker's state machine and the failure budget are pure functions of the
time they are given, so they are tested without a clock.
Generators and tests live in `http-env-gen`.
