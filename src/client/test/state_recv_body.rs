use http::Response;

use crate::CloseReason;
use crate::client::RecvBodyResult;
use crate::client::test::TestSliceExt;

use super::scenario::Scenario;

#[test]
fn recv_body_close_delimited() {
    let scenario = Scenario::builder().get("https://q.test").build();

    let mut call = scenario.to_recv_body();

    let mut output = vec![0; 1024];

    assert!(call.can_proceed());

    let (input_used, output_used) = call.read(b"hello", &mut output).unwrap();
    assert_eq!(input_used, 5);
    assert_eq!(output_used, 5);

    let inner = call.inner();
    let reason = *inner.close_reason.first().unwrap();

    assert_eq!(reason, CloseReason::CloseDelimitedBody);
    assert_eq!(output[..output_used].as_str(), "hello");
    assert!(call.can_proceed());
}

#[test]
fn recv_body_chunked_partial() {
    let scenario = Scenario::builder()
        .get("https://q.test")
        .response(
            Response::builder()
                .header("transfer-encoding", "chunked")
                .body(())
                .unwrap(),
        )
        .build();

    let mut call = scenario.to_recv_body();

    let mut output = vec![0; 1024];

    let (input_used, output_used) = call.read(b"5\r", &mut output).unwrap();
    assert_eq!(input_used, 0);
    assert_eq!(output_used, 0);
    assert!(!call.can_proceed());

    let (input_used, output_used) = call.read(b"5\r\nhel", &mut output).unwrap();
    assert_eq!(input_used, 6);
    assert_eq!(output_used, 3);
    assert!(!call.can_proceed());

    let (input_used, output_used) = call.read(b"lo", &mut output).unwrap();
    assert_eq!(input_used, 2);
    assert_eq!(output_used, 2);
    assert!(!call.can_proceed());

    let (input_used, output_used) = call.read(b"\r\n", &mut output).unwrap();
    assert_eq!(input_used, 2);
    assert_eq!(output_used, 0);
    assert!(!call.can_proceed());

    let (input_used, output_used) = call.read(b"0\r\n\r\n", &mut output).unwrap();
    assert_eq!(input_used, 5);
    assert_eq!(output_used, 0);
    assert!(call.can_proceed());
}

#[test]
fn recv_body_chunked_full() {
    let scenario = Scenario::builder()
        .get("https://q.test")
        .response(
            Response::builder()
                .header("transfer-encoding", "chunked")
                .body(())
                .unwrap(),
        )
        .build();

    let mut call = scenario.to_recv_body();

    let mut output = vec![0; 1024];

    // this is the default
    // call.stop_on_chunk_boundary(false);

    let (input_used, output_used) = call.read(b"5\r\nhello\r\n0\r\n\r\n", &mut output).unwrap();
    assert_eq!(input_used, 15);
    assert_eq!(output_used, 5);
    assert_eq!(output[..output_used].as_str(), "hello");
    assert!(call.can_proceed());

    // The client also accepts padded sizes.
    let mut call = scenario.to_recv_body();
    let input = b" 5\t\r\nhello\r\n 0 \r\n\r\n";
    let mut output = [0; 16];
    assert_eq!(call.read(input, &mut output).unwrap(), (input.len(), 5));
    assert_eq!(&output[..5], b"hello");
    assert!(call.can_proceed());
}

#[test]
fn recv_body_chunked_stop_boundary() {
    let scenario = Scenario::builder()
        .get("https://q.test")
        .response(
            Response::builder()
                .header("transfer-encoding", "chunked")
                .body(())
                .unwrap(),
        )
        .build();

    let mut call = scenario.to_recv_body();

    let mut output = vec![0; 1024];

    call.stop_on_chunk_boundary(true);

    // chunk reading starts on boundary.
    assert!(call.is_on_chunk_boundary());

    let (input_used, output_used) = call.read(b"5\r\nhello\r\n0\r\n\r\n", &mut output).unwrap();
    assert_eq!(input_used, 10);
    assert_eq!(output_used, 5);
    assert_eq!(output[..output_used].as_str(), "hello");

    // chunk reading stops on chunk boundary.
    assert!(call.is_on_chunk_boundary());

    let (input_used, output_used) = call.read(b"0\r\n\r\n", &mut output).unwrap();
    assert_eq!(input_used, 5);
    assert_eq!(output_used, 0);
    assert!(call.can_proceed());
}

#[test]
fn recv_body_content_length() {
    let scenario = Scenario::builder()
        .get("https://q.test")
        .response(
            Response::builder()
                .header("content-length", "5")
                .body(())
                .unwrap(),
        )
        .build();

    let mut call = scenario.to_recv_body();

    let mut output = vec![0; 1024];

    let (input_used, output_used) = call.read(b"hel", &mut output).unwrap();
    assert_eq!(input_used, 3);
    assert_eq!(output_used, 3);
    assert_eq!(output[..output_used].as_str(), "hel");
    assert!(!call.can_proceed());

    let (input_used, output_used) = call.read(b"lo", &mut output).unwrap();
    assert_eq!(input_used, 2);
    assert_eq!(output_used, 2);
    assert_eq!(output[..output_used].as_str(), "lo");
    assert!(call.can_proceed());
}

#[test]
fn recv_body_chunked_without_final_crlf() {
    let proceed = |status: u16, input: &[u8]| {
        let scenario = Scenario::builder()
            .get("https://q.test")
            .response(
                Response::builder()
                    .status(status)
                    .header("location", "/next")
                    .header("transfer-encoding", "chunked")
                    .body(())
                    .unwrap(),
            )
            .build();
        let mut call = scenario.to_recv_body();
        assert_eq!(call.read(input, &mut [0; 16]).unwrap(), (input.len(), 2));
        call.proceed()
    };

    // The last chunk is missing.
    assert!(proceed(302, b"2\r\nOK\r\n").is_none());

    let Some(RecvBodyResult::Redirect(call)) = proceed(302, b"2\r\nOK\r\n0\r\n") else {
        panic!("expected a redirect");
    };
    assert!(call.must_close_connection());

    let Some(RecvBodyResult::Cleanup(call)) = proceed(200, b"2\r\nOK\r\n0\r\n") else {
        panic!("expected cleanup");
    };
    assert!(call.must_close_connection());

    // A complete body leaves the connection open.
    let Some(RecvBodyResult::Redirect(call)) = proceed(302, b"2\r\nOK\r\n0\r\n\r\n") else {
        panic!("expected a redirect");
    };
    assert!(!call.must_close_connection());
}
