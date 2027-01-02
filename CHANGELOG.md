# Unreleased

  * Ignore `Expect: 100-continue` on HTTP/1.0 requests #93
  * Accept `Transfer-Encoding` in HTTP/1.0 requests (breaking) #91
  * Return an error for `CONNECT` without an authority #88
  * Don't choose chunked for HTTP/1.0 requests (breaking) #86
  * Don't end a chunked body when the output is full #85

# 0.7.3

  * Recognize header tokens beside non-ASCII bytes #81
  * Frame client responses by the final transfer coding #80
  * Keep the client waiting after interim 1xx responses #79
  * Follow redirects with unescaped spaces and UTF-8 in `Location` #75
  * Reject malformed chunk-size lines #74
  * Close the connection after an ignored request body #73
  * Percent-decode credentials from the URI #70
  * Drop body headers when a redirect changes the method #69
  * Drop the `Host` header on redirect to another host #68
  * Resolve query-only, dot-segment and fragment redirect targets like curl #66
  * Support the HTTP `QUERY` method #67

# 0.7.2

  * Add `Call::absolute_form` to send absolute-form request targets to HTTP proxies #65
  * Accept header fields on 100 Continue responses #62
  * Keep a chunked body open until the terminating chunk fits in the output buffer #61
  * Allow any final status after rejecting 100-continue #60
  * Recognize response `Connection: close` tokens #58
  * Validate request `Transfer-Encoding` across all header lines #57
  * Frame HTTP/1.0 responses without chunked coding #56
  * Reject client requests with chunked `Transfer-Encoding` and `Content-Length` #55
  * Allow servers to abandon unread request bodies #54
  * Reject requests with both `Transfer-Encoding` and `Content-Length` #53
  * Add `Reply<RecvBody>::consume_direct_read` to read request bodies without copying #52
  * Treat unframed requests as having no body #50
  * Go straight to `Cleanup` for zero-length responses #49

# 0.7.1

  * Detect chunked consistently in `Transfer-Encoding` lists #48
  * Allow `Content-Length` and `Transfer-Encoding` on HEAD and 304 responses #47

# 0.7.0

  * Honor HTTP/1.0 persistence and `Connection: close` when reusing connections #46
  * Return an error instead of panicking on header names over 65535 bytes #44

# 0.6.5

  * Add `client::header_raw` to preserve request header casing #43

# 0.6.4

  * Add `ArrayVec::try_push()` #42

# 0.6.3

  * Implement `Clone`, `PartialEq`, `Eq` and `Default` for `ArrayVec` #41
  * Resolve network-path references in redirect `Location` #40

# 0.6.2

  * Align `Content-Length` handling with libcurl #39
  * Match `Connection` header options as case-insensitive tokens #38
  * Keep headers after an empty value in the partial response parser #37
  * Return an error instead of panicking on status codes below 100 #35

# 0.6.1

  * Add missing `LICENSE-APACHE.txt` #33

# 0.6.0

  * Bump MSRV to 1.85 and edition 2024 (breaking) #31
  * Handle 1xx responses beyond 100-continue #30

# 0.5.3

  * Handle unsolicited 100-continue #29

# 0.5.2

  * Add initial slash when the query follows the host directly #26

# 0.5.1

  * Skip `SendBody` on explicit `Content-Length: 0` #25

# 0.5.0

  * Make server `CONNECT` flow RFC compliant #24
  * Add `force_recv_body` to read a body the method forbids #24
  * Rename `send_body_despite_method` to `force_send_body` (breaking) #24
  * Return an error instead of panicking on invalid URI characters #23

# 0.4.2

  * Add `Call<RecvBody>::is_ended_chunked` to detect abruptly closed chunked bodies #22

# 0.4.1

  * Fix setting cookie on redirect request

# 0.4.0

  * Merge `Call`, `CallHolder` and `Flow` into `Call` (breaking) #20
  * Add server implementation behind the `server` feature #14

# 0.3.5

  * Fix method body check for `allow_non_standard_methods`

# 0.3.4

  * Skip method body check with `allow_non_standard_methods`

# 0.3.3

  * Fix HTTP response missing version #19

# 0.3.2

  * Allow non-standard methods #18

# 0.3.1

  * Append non-standard port to `Host` header #17
  * Make `Error` `#[non_exhaustive]` (breaking)

# 0.3.0

  * Pass `allow_partial_redirect` as argument (breaking) #12

# 0.2.5

  * Reduce stack usage #11
