//! Responses to HTTP/1.0 requests.
//!
//! Chunked coding is HTTP/1.1 only (RFC 9112 section 7.1), so a body without
//! a Content-Length is close delimited. An HTTP/1.0 client assumes the server
//! closes unless the response says `Connection: keep-alive`
//! (RFC 9112 Appendix C.2.2).

use http::{Request, Response, Version};

use crate::server::state::Cleanup;
use crate::server::{RecvRequestResult, Reply, SendResponseResult};

use super::scenario::Scenario;

struct Exchange {
    head: String,
    body: Vec<u8>,
    reply: Reply<Cleanup>,
}

/// Run a request/response pair through SendResponse and SendBody, collecting
/// the bytes written for the head and the body.
fn exchange(request: Request<()>, response: Response<()>, body: &[u8]) -> Exchange {
    let scenario = Scenario::builder()
        .request(request)
        .response(response)
        .build();

    let mut reply = scenario.to_send_response();
    let mut output = vec![0; 1024];
    let n = reply.write(&mut output).unwrap();
    let head = String::from_utf8(output[..n].to_vec()).unwrap();
    assert!(reply.is_finished());

    let mut reply = match reply.proceed() {
        SendResponseResult::SendBody(reply) => reply,
        SendResponseResult::Cleanup(reply) => {
            assert!(body.is_empty(), "no SendBody state to send the body in");
            return Exchange {
                head,
                body: vec![],
                reply,
            };
        }
    };

    let mut written = Vec::new();
    if !body.is_empty() {
        let (input_used, output_used) = reply.write(body, &mut output).unwrap();
        assert_eq!(input_used, body.len());
        written.extend_from_slice(&output[..output_used]);
    }
    let (input_used, output_used) = reply.write(&[], &mut output).unwrap();
    assert_eq!(input_used, 0);
    written.extend_from_slice(&output[..output_used]);
    assert!(reply.is_finished());

    Exchange {
        head,
        body: written,
        reply: reply.proceed(),
    }
}

fn get10(connection: Option<&str>) -> Request<()> {
    let mut builder = Request::get("/path").version(Version::HTTP_10);
    if let Some(v) = connection {
        builder = builder.header("connection", v);
    }
    builder.body(()).unwrap()
}

#[test]
fn without_length_is_close_delimited() {
    let response = Response::builder().status(200).body(()).unwrap();
    let ex = exchange(get10(None), response, b"hello");

    assert_eq!(ex.head, "HTTP/1.0 200 OK\r\n\r\n");
    assert_eq!(ex.body, b"hello");
    assert!(ex.reply.must_close_connection());
    assert_eq!(
        ex.reply.close_reason(),
        Some("response body is close delimited")
    );
}

#[test]
fn keep_alive_without_length_closes() {
    let response = Response::builder().status(200).body(()).unwrap();
    let ex = exchange(get10(Some("keep-alive")), response, b"hello");

    assert_eq!(ex.head, "HTTP/1.0 200 OK\r\n\r\n");
    assert_eq!(ex.body, b"hello");
    assert!(ex.reply.must_close_connection());
    assert_eq!(
        ex.reply.close_reason(),
        Some("response body is close delimited")
    );
}

#[test]
fn keep_alive_with_content_length_stays_open() {
    let response = Response::builder()
        .status(200)
        .header("content-length", "5")
        .body(())
        .unwrap();
    let ex = exchange(get10(Some("keep-alive")), response, b"hello");

    assert_eq!(
        ex.head,
        "HTTP/1.0 200 OK\r\n\
        connection: keep-alive\r\n\
        content-length: 5\r\n\
        \r\n"
    );
    assert_eq!(ex.body, b"hello");
    assert!(!ex.reply.must_close_connection());
}

#[test]
fn keep_alive_with_server_close() {
    let response = Response::builder()
        .status(200)
        .header("connection", "close")
        .header("content-length", "5")
        .body(())
        .unwrap();
    let ex = exchange(get10(Some("keep-alive")), response, b"hello");

    assert_eq!(
        ex.head,
        "HTTP/1.0 200 OK\r\n\
        connection: close\r\n\
        content-length: 5\r\n\
        \r\n"
    );
    assert!(ex.reply.must_close_connection());
}

#[test]
fn keep_alive_header_already_present_is_not_repeated() {
    let response = Response::builder()
        .status(200)
        .header("connection", "Keep-Alive")
        .header("content-length", "5")
        .body(())
        .unwrap();
    let ex = exchange(get10(Some("keep-alive")), response, b"hello");

    assert_eq!(
        ex.head,
        "HTTP/1.0 200 OK\r\n\
        connection: Keep-Alive\r\n\
        content-length: 5\r\n\
        \r\n"
    );
    assert!(!ex.reply.must_close_connection());
}

#[test]
fn keep_alive_head_without_length_stays_open() {
    let request = Request::head("/path")
        .version(Version::HTTP_10)
        .header("connection", "keep-alive")
        .body(())
        .unwrap();
    let response = Response::builder().status(200).body(()).unwrap();
    let ex = exchange(request, response, b"");

    assert_eq!(
        ex.head,
        "HTTP/1.0 200 OK\r\n\
        connection: keep-alive\r\n\
        \r\n"
    );
    assert!(ex.body.is_empty());
    assert!(!ex.reply.must_close_connection());
}

#[test]
fn keep_alive_204_stays_open() {
    let response = Response::builder().status(204).body(()).unwrap();
    let ex = exchange(get10(Some("keep-alive")), response, b"");

    assert_eq!(
        ex.head,
        "HTTP/1.0 204 No Content\r\n\
        connection: keep-alive\r\n\
        \r\n"
    );
    assert!(ex.body.is_empty());
    assert!(!ex.reply.must_close_connection());
}

#[test]
fn caller_transfer_encoding_is_dropped() {
    let response = Response::builder()
        .status(200)
        .header("transfer-encoding", "chunked")
        .body(())
        .unwrap();
    let ex = exchange(get10(Some("keep-alive")), response, b"hello");

    assert_eq!(ex.head, "HTTP/1.0 200 OK\r\n\r\n");
    assert_eq!(ex.body, b"hello");
    assert!(ex.reply.must_close_connection());
}

#[test]
fn unsupported_transfer_coding_is_rejected() {
    for coding in ["gzip", "gzip, chunked"] {
        let response = Response::builder()
            .header("transfer-encoding", coding)
            .body(())
            .unwrap();
        let scenario = Scenario::builder().request(get10(None)).build();
        assert!(matches!(
            scenario.to_provide_response().provide(response),
            Err(crate::Error::BadHeader(_))
        ));
    }
}

#[test]
fn close_delimited_direct_write() {
    let scenario = Scenario::builder()
        .request(get10(None))
        .response(Response::builder().status(200).body(()).unwrap())
        .build();
    let mut reply = scenario.to_send_body();

    assert!(!reply.is_chunked());
    assert_eq!(reply.calculate_max_input(123), 123);

    reply.consume_direct_write(1_000_000).unwrap();
    assert!(!reply.is_finished());

    let mut output = vec![0; 16];
    assert_eq!(reply.write(&[], &mut output).unwrap(), (0, 0));
    assert!(reply.is_finished());

    let reply = reply.proceed();
    assert!(reply.must_close_connection());
}

#[test]
fn close_delimited_direct_write_after_finish_is_rejected() {
    let scenario = Scenario::builder()
        .request(get10(None))
        .response(Response::builder().status(200).body(()).unwrap())
        .build();
    let mut reply = scenario.to_send_body();
    reply.write(&[], &mut []).unwrap();
    assert!(matches!(
        reply.consume_direct_write(1),
        Err(crate::Error::BodyContentAfterFinish)
    ));
}

#[test]
fn http11_without_length_is_still_chunked() {
    let request = Request::get("/path").body(()).unwrap();
    let response = Response::builder().status(200).body(()).unwrap();
    let ex = exchange(request, response, b"hello");

    assert_eq!(
        ex.head,
        "HTTP/1.1 200 OK\r\n\
        transfer-encoding: chunked\r\n\
        \r\n"
    );
    assert_eq!(ex.body, b"5\r\nhello\r\n0\r\n\r\n");
    assert!(!ex.reply.must_close_connection());
}

#[test]
fn keep_alive_response_connection_close_token_closes() {
    let response = Response::builder()
        .status(200)
        .header("connection", "upgrade, Close")
        .header("content-length", "5")
        .body(())
        .unwrap();
    let ex = exchange(get10(Some("keep-alive")), response, b"hello");

    assert!(ex.reply.must_close_connection());
    assert!(!ex.head.contains("connection: keep-alive\r\n"));
}

#[test]
fn close_delimited_response_does_not_advertise_keep_alive() {
    let response = Response::builder()
        .header("connection", "keep-alive")
        .body(())
        .unwrap();
    let ex = exchange(get10(Some("keep-alive")), response, b"hello");
    assert!(ex.reply.must_close_connection());
    assert!(!ex.head.contains("connection: keep-alive"));
}

#[test]
fn close_delimited_response_preserves_other_connection_tokens() {
    let response = Response::builder()
        .header("connection", "upgrade, Keep-Alive")
        .header("connection", "other")
        .body(())
        .unwrap();
    let ex = exchange(get10(Some("keep-alive")), response, b"hello");
    assert!(ex.reply.must_close_connection());
    assert!(ex.head.contains("connection: upgrade\r\n"));
    assert!(ex.head.contains("connection: other\r\n"));
    assert!(!ex.head.to_ascii_lowercase().contains("keep-alive"));
}

#[test]
fn http10_ignores_expect_100() {
    for (framing, body) in [
        ("content-length: 5", &b"hello"[..]),
        (
            "transfer-encoding: chunked",
            &b"5\r\nhello\r\n0\r\n\r\n"[..],
        ),
    ] {
        let raw = format!(
            "POST /path HTTP/1.0\r\n\
            expect: 100-continue\r\n\
            {framing}\r\n\
            \r\n"
        );
        let mut reply = Reply::new().unwrap();
        let (used, req) = reply.try_request(raw.as_bytes()).unwrap();
        assert_eq!(used, raw.len());
        assert!(req.is_some());

        let RecvRequestResult::RecvBody(mut reply) = reply.proceed().unwrap() else {
            panic!("expected RecvBody with {framing}");
        };
        let mut body_buf = [0; 16];
        let (in_used, out_used) = reply.read(body, &mut body_buf).unwrap();
        assert_eq!(in_used, body.len());
        assert_eq!(&body_buf[..out_used], b"hello");
        assert!(reply.is_ended());

        let raw11 = format!(
            "POST /path HTTP/1.1\r\n\
            host: example.com\r\n\
            expect: 100-continue\r\n\
            {framing}\r\n\
            \r\n"
        );
        let mut reply = Reply::new().unwrap();
        let (used, req) = reply.try_request(raw11.as_bytes()).unwrap();
        assert_eq!(used, raw11.len());
        assert!(req.is_some());
        assert!(matches!(
            reply.proceed(),
            Some(RecvRequestResult::Send100(_))
        ));
    }
}

#[test]
fn keep_alive_chunked_request_closes() {
    let raw = b"POST /path HTTP/1.0\r\n\
        connection: keep-alive\r\n\
        transfer-encoding: chunked\r\n\
        \r\n";
    let mut reply = Reply::new().unwrap();
    let (used, req) = reply.try_request(raw).unwrap();
    assert_eq!(used, raw.len());
    assert!(req.is_some());

    let RecvRequestResult::RecvBody(mut reply) = reply.proceed().unwrap() else {
        panic!("expected RecvBody");
    };
    let mut body_buf = vec![0; 16];
    let (in_used, out_used) = reply
        .read(b"5\r\nhello\r\n0\r\n\r\n", &mut body_buf)
        .unwrap();
    assert_eq!(in_used, 15);
    assert_eq!(&body_buf[..out_used], b"hello");
    assert!(reply.is_ended());

    let response = Response::builder()
        .status(200)
        .header("content-length", "5")
        .header("connection", "keep-alive")
        .body(())
        .unwrap();
    let mut reply = reply.proceed().unwrap().provide(response).unwrap();

    let mut output = vec![0; 1024];
    let n = reply.write(&mut output).unwrap();
    let head = String::from_utf8(output[..n].to_vec()).unwrap();
    assert!(reply.is_finished());
    assert!(!head.to_ascii_lowercase().contains("keep-alive"));

    let SendResponseResult::SendBody(mut reply) = reply.proceed() else {
        panic!("expected SendBody");
    };
    let (in_used, out_used) = reply.write(b"hello", &mut output).unwrap();
    assert_eq!(in_used, 5);
    assert_eq!(&output[..out_used], b"hello");
    let (in_used, out_used) = reply.write(&[], &mut output).unwrap();
    assert_eq!(in_used, 0);
    assert_eq!(out_used, 0);
    assert!(reply.is_finished());

    let reply = reply.proceed();
    assert!(reply.must_close_connection());
    assert_eq!(
        reply.close_reason(),
        Some("client sent HTTP/1.0 with transfer-encoding")
    );

    // Same request with HTTP/1.1 (without connection headers) does not have to close.
    let raw11 = b"POST /path HTTP/1.1\r\n\
        host: example.com\r\n\
        transfer-encoding: chunked\r\n\
        \r\n";
    let mut reply = Reply::new().unwrap();
    let (used, req) = reply.try_request(raw11).unwrap();
    assert_eq!(used, raw11.len());
    assert!(req.is_some());

    let RecvRequestResult::RecvBody(mut reply) = reply.proceed().unwrap() else {
        panic!("expected RecvBody");
    };
    reply
        .read(b"5\r\nhello\r\n0\r\n\r\n", &mut body_buf)
        .unwrap();
    assert!(reply.is_ended());

    let response = Response::builder()
        .status(200)
        .header("content-length", "5")
        .body(())
        .unwrap();
    let mut reply = reply.proceed().unwrap().provide(response).unwrap();
    reply.write(&mut output).unwrap();

    let SendResponseResult::SendBody(mut reply) = reply.proceed() else {
        panic!("expected SendBody");
    };
    reply.write(b"hello", &mut output).unwrap();
    reply.write(&[], &mut output).unwrap();

    let reply = reply.proceed();
    assert!(!reply.must_close_connection());
}
