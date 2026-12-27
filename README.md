# http-backend-dexador

MIT. Sync [`http-protocol`](https://github.com/egao1980/http-protocol) backend over [dexador](https://github.com/fukamachi/dexador). **OCI: 0.4.0.**

| Concern | Behavior |
|---------|----------|
| `Accept-Encoding` | `default-accept-encoding`. gzip / deflate (`http-encoding-chipz`), `br` (`http-encoding-brotli`) and `zstd` (`http-encoding-zstd`) load with the system, none at run time (#66); `snappy` is offered only when the app loads `http-encoding-snappy`. |
| Response CE | Auto-decode. Dexador already unwraps gzip/deflate; this backend handles `br` / `zstd` |
| Request CE | Opt-in `:content-encoding` |
| Headers | http-protocol `merge-headers` (0.2.10): a request header replaces the client header of the same name; a NIL value sends none, also of the `User-Agent`, `Host`, `Accept` and `Connection` dexador adds itself (#50). A method or header name that is not an RFC 9110 token, CR / LF / NUL in a header value, or a space or control character in the URL signals `http-protocol-error` before anything is sent, on every redirect hop too (0.2.12, #56); the message names the header, never its value. |
| Bodies | `http-protocol` ≥ **0.2.0**: `:form-data` / typed `:data` / `:content` / `:files` reach the origin as http-protocol encoded them (#32). Dexador encodes a body again when its Content-Type is exactly `application/x-www-form-urlencoded` (it takes a non-string for an alist) or starts with `multipart/`. So an urlencoded body goes to it as the string it encodes, and any other such body (multipart, or a coded urlencoded body) keeps its octets, with a leading space in the Content-Type value: optional whitespace before a field value (RFC 9112 §5), which the recipient strips. Multipart and `:content-encoding` bodies are built in memory, as Requests does, because dexador has no stream writer. A stream passed as `:content` signals `unsupported-operation` (use `http-backend-async`). |
| Redirects | Followed by the backend, one dexador request per hop (#33), with http-backend-async's rules. 307/308 resend the method and body. 301/302/303 become a GET (HEAD stays HEAD) without the body or its headers. A redirect to another origin drops `Authorization`, `Proxy-Authorization` and `Cookie` (the cookie jar adds the new origin's), and from 0.4.0 on `traceparent`, `tracestate` and `baggage`, so http-protocol's `:trace-context` works (#77). `response-history` lists the redirects, oldest first. More than `:max-redirects` (default 5) signals `http-redirect-error`; `:max-redirects 0` returns the 3xx itself. Before 0.2.1 dexador followed them: the history was empty, the GET after a 303 sent the POST body again, and `Host` lost the port on another origin. |
| Timeouts | See below. Every phase failure is an `http-timeout-error`. |
| Proxy | `effective-proxy-config` (request `:proxy`, then the client's, then the system default) → `resolve-proxy` for the URL → dexador `:proxy` URL, or NIL for direct. Plain HTTP through an HTTP proxy goes out in absolute-form (`GET http://host/path`, RFC 9112 §3.2.2), which needs dexador ≥ 0.9.16.1 (the egao1980/dexador fork; 0.9.16 sent the origin-form and squid answered 400). With an older dexador such a request signals `unsupported-operation` instead. HTTPS goes through `CONNECT`. `no_proxy` is honoured. SOCKS5 / `socks5h` go out as `socks5://`. SOCKS4 and SOCKS5 with credentials signal `unsupported-operation`, because dexador has neither: use `http-backend-async`. An `https://` proxy URL (TLS to the proxy, e.g. `HTTPS_PROXY=https://…`) signals `http-protocol:proxy-tls-unsupported` (an `unsupported-operation`, operation `:https-proxy`) before any connection opens (http-protocol#53). dexador dials every proxy in plain TCP, which would send the request line and `Proxy-Authorization` in cleartext. A TLS stream handed to dexador would not help: after a failed request dexador dials a new connection on its own, in plain TCP. The restart `use-value` takes another proxy URL, or NIL to connect directly. `http-backend-async` speaks TLS to an `https://` proxy. Error messages leave the proxy credentials out. |
| Retry | `effective-retry` (request `:retry`, then the client's), as on `http-backend-async` (#22): a status in the policy's list, or a connection / TLS / timeout failure on an allowed method, is tried again after `retry-delay-seconds` (Retry-After honoured). |
| Errors | Socket, resolver and stream failures are `http-connection-error`, and so is a proxy that refuses `CONNECT` (status in the message, #30) or a SOCKS5 connect. A connection that ends before the response head, or before the end of the body (`Content-Length` not reached, chunked body without its last chunk), is `http-incomplete-response`: from `send`, or from a read of a streamed body (0.2.12, dexador ≥ 0.9.16.6, #58). Before 0.2.12 a short body came back padded with zeros, or as a stream that just ended. On Windows (WinHTTP) a chunked body cut short is WinHTTP error 12152, an `http-connection-error`. A TLS failure (certificate verify failed, handshake) is `http-tls-error`, with the OpenSSL reason in the message (#31). Timeouts stay `http-timeout-error`. |
| Size limits | http-protocol's client `:defaults` keys and specials (0.3.0, http-protocol ≥ 0.8.0, dexador ≥ 0.9.16.7, #59): `:max-response-header-octets` (1 MiB), `:max-response-body-octets` (1 GiB, a body read whole: a larger Content-Length is refused before it is allocated, a chunked body is counted on the wire, a gzip / deflate / br / zstd body again once decoded), `:max-content-codings` (5). NIL: no limit. Past one: `http-response-too-large`, and the connection is closed. `:want-stream t` bodies have no body limit. dexador returns a 1xx as the response, so `:max-interim-responses` has nothing to count. On Windows (WinHTTP reads the head and body) only the decoded and codings limits hold. |
| Content-Type | A raw `:content` with no Content-Type goes out without one, as requests and httpx send it (#35). Before 0.2.8 dexador added `text/plain`. Windows (WinHTTP) too, with dexador ≥ 0.9.16.3. |
| 4xx/5xx | Returned as `http-response` (httpx style); `:raise-for-status t` to signal |

## Timeouts

`effective-timeout` (request over client; nothing set means 30 s total) is
applied as follows:

- **connect / read** → dexador `:connect-timeout` / `:read-timeout`. Each
  falls back to `:total`, then 10 s. Connect is in whole seconds. Read is exact
  on SBCL off Windows (usocket makes it the fd-stream's timeout, a float), so
  `:read 1.5` waits 1.5 s; elsewhere it rounds up to whole seconds.
- **total** caps the whole attempt, body included for a slurped response. A
  bare number is `:total`, so `:timeout 2.0` fails a 5 s response after 2 s on
  HTTP and HTTPS alike. On SBCL off Windows it is an `io-socket` deadline
  (`with-io-deadline`; expiry maps to `io-socket:io-timeout`). Elsewhere —
  non-SBCL Lisps and Windows, where dexador runs over WinHTTP, whose blocking
  calls no deadline reaches — each dexador call runs in a thread of its own,
  and `send` waits for it no longer than what is left of `:total`, then
  signals `http-timeout-error` (#29, #55). WinHTTP's own timeouts bound one
  phase each and are checked late: a 1 s receive timeout ended a call to a
  silent server after 1.3 s to more than 4 s on windows-latest. The call it
  gave up on ends when its timeouts fire or its response ends; it works on a
  copy of the cookie jar, so a late response changes nothing. `:read` on
  Windows is WinHTTP's receive timeout alone, so it can fire late in the same
  way.
- **read on HTTPS**: dexador puts `:read-timeout` on the socket's fd-stream,
  but cl+ssl's default socket BIO reads the raw descriptor, so that timeout
  never fired on HTTPS (#24). A request with its own read phase (`:read` with
  no `:total`, or one shorter than `:total`) therefore uses cl+ssl's Lisp BIO.
  Its TLS reads then go through the fd-stream, and silence longer than `:read`
  ends the request while a body that keeps arriving is not cut off. An
  `http://` URL that follows redirects (the default) uses it too, because its
  redirect to `https://` reads over the same BIO; `:max-redirects 0` keeps the
  socket BIO. The Lisp BIO costs throughput: 20 MB over loopback took 120 ms
  with it and 15–35 ms without.
- **streamed bodies** (`:want-stream t`) are read after `send` returns, so
  `:total` bounds `send` (status line and headers) but not the reads after it.
  Each body read waits at most the read timeout (`:read`, else `:total`, else
  10 s), as with urllib3 and httpx, and as with http-backend-async: a stalled
  body ends, and a body that keeps arriving is not cut off. A streamed HTTPS
  response therefore always reads through the Lisp BIO, and a timeout in a
  body read is an `http-timeout-error`. Before this, HTTPS streams ignored the
  timeout: a body silent for 6 s under `:timeout 2.0` waited it out. A
  streamed body is always binary (`:force-binary t`), because http-protocol
  buffers octets.

```lisp
(asdf:load-system "http-backend-dexador")
(let ((*http-backend* (http-backend-dexador:make-dexador-backend)))
  (http:get "https://example.com/" :timeout '(:connect 5 :read 10)))
```

## Connection pools

dexador sets a connection's read timeout and BIO only when it opens it, and its
one pool is keyed by `scheme://authority`. A reused connection therefore kept
the timeout of the request that opened it: `:read 1` after a default request
waited out the old 30 s, and a `:timeout 1` request cut later ones short.
The backend keeps one dexador pool per kind of connection and binds
`dexador:*connection-pool*` to it for each call:

- plain HTTP: one pool per read timeout and BIO (a redirect to `https://`
  opens TLS in it);
- HTTPS over cl+ssl's socket BIO: one pool (that BIO never sees the read
  timeout; the total deadline bounds those requests);
- HTTPS over the Lisp BIO: one pool per read timeout;
- the proxy is part of the key, so a direct request never gets a proxied
  connection;
- so is `:verify`. The certificate is checked only when a connection opens,
  and the pools belong to the backend and are shared by every client, so a
  `:verify nil` client's connection never serves a client that verifies.

At most `*max-connection-pools*` (8) pools are kept; making one more closes
the idle connections of the least recently used. `(clear-connection-pools)`
closes every idle connection.

A streamed body reads and closes with its own pool bound, so its connection
goes back to that pool when the body ends (before this it went to dexador's
global pool and was never reused). Closed before the end, the connection is
closed instead: dexador would pool it with unread body octets still on the
wire.

`listen` on a streamed body never blocks and never fails: it is true when
an octet is buffered or already on the wire. That comes from dexador
0.9.16.2 (egao1980/dexador fork): its body streams have a `listen` that
does not wait for the next chunk (#43, #45). http-protocol's live reads (SSE, `stream-read-available`)
rely on it.

dexador resends a request once on a new connection when a reused one fails,
and does not look at the method. POST, PATCH and the other non-idempotent
methods (RFC 9110 §9.2.2) therefore never start on a pooled connection: they
open a fresh one, which goes back into the pool afterwards. Since dexador
0.9.16.3 a read timeout is not resent (#28): a `:read` timeout on a reused
connection ends after `:read`, and the request went out once.

## Test

```bash
cl-repo test
```

The suite runs against loopback servers (plain and TLS, with a self-signed test certificate in
`tests/certs/`). It covers mocks of `dex:request`, proxy resolution, the read / total deadlines,
request bodies as the origin receives them, and redirects with their history.

## Publish

Source publish to GHCR runs from this repo; packaging metadata lives in the `.asd`:

```bash
gh workflow run publish-checkout.yml -R egao1980/http-backend-dexador
```
