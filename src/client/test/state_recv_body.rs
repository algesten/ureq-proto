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
    // (input, is_ending_chunked, is_ended_chunked, can_proceed)
    let cases: [(&[u8], bool, bool, bool); 3] = [
        (b"2\r\nOK\r\n", false, false, false),
        (b"2\r\nOK\r\n0\r\n", true, true, true),
        (b"2\r\nOK\r\n0\r\n\r\n", false, true, true),
    ];

    for status in [200, 302] {
        for (input, is_ending, is_ended, can_proceed) in cases {
            let mut call = chunked_response(status).to_recv_body();
            assert_eq!(call.read(input, &mut [0; 16]).unwrap(), (input.len(), 2));
            assert_eq!(call.is_ending_chunked(), is_ending);
            assert_eq!(call.is_ended_chunked(), is_ended);
            assert_eq!(call.can_proceed(), can_proceed);

            // (is redirect, must close)
            let result = call.proceed().map(|result| match result {
                RecvBodyResult::Redirect(call) => (true, call.must_close_connection()),
                RecvBodyResult::Cleanup(call) => (false, call.must_close_connection()),
            });
            assert_eq!(result, can_proceed.then_some((status == 302, is_ending)));
        }
    }
}

#[test]
fn recv_body_chunked_final_crlf_in_separate_read() {
    let mut call = chunked_response(200).to_recv_body();
    let mut output = [0; 16];

    assert_eq!(
        call.read(b"2\r\nOK\r\n0\r\n", &mut output).unwrap(),
        (10, 2)
    );
    assert!(call.is_ending_chunked());

    assert_eq!(call.read(b"\r\n", &mut output).unwrap(), (2, 0));
    assert!(!call.is_ending_chunked());

    let Some(RecvBodyResult::Cleanup(call)) = call.proceed() else {
        panic!("expected cleanup");
    };
    assert!(!call.must_close_connection());
}

fn chunked_response(status: u16) -> Scenario {
    Scenario::builder()
        .get("https://q.test")
        .response(
            Response::builder()
                .status(status)
                .header("location", "/next")
                .header("transfer-encoding", "chunked")
                .body(())
                .unwrap(),
        )
        .build()
}
