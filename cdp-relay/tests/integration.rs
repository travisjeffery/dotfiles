use std::collections::HashMap;
use std::net::SocketAddr;
use std::path::PathBuf;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use chrome_cdp_relay::cli::Config;
use chrome_cdp_relay::http::{read_http_request, write_json_response, PrefixedStream};
use chrome_cdp_relay::relay::{start_relay_with_discovery, RunningRelay};
use chrome_cdp_relay::state::{random_hex, RelayStateFile};
use futures_util::{SinkExt, StreamExt};
use serde_json::{json, Value};
use tokio::io::{AsyncReadExt, AsyncWriteExt};
use tokio::net::{TcpListener, TcpStream};
use tokio::sync::{mpsc, watch};
use tokio_tungstenite::tungstenite::client::IntoClientRequest;
use tokio_tungstenite::tungstenite::http::HeaderValue;
use tokio_tungstenite::tungstenite::Message;

#[derive(Debug, Clone)]
struct RecordedCommand {
    id: u64,
    method: String,
    params: Value,
    session_id: Option<String>,
}

struct MockUpstreamState {
    targets: Vec<Value>,
    recorded: Vec<RecordedCommand>,
    next_session: u64,
    next_ctx: u64,
    next_target: u64,
    session_to_target: HashMap<String, String>,
    emit_attached_event_before_response: bool,
}

struct MockUpstream {
    addr: SocketAddr,
    ws_url: String,
    http_url: String,
    ws_connections: Arc<AtomicUsize>,
    state: Arc<Mutex<MockUpstreamState>>,
    event_tx: mpsc::UnboundedSender<Value>,
    close_upstream_tx: watch::Sender<bool>,
}

impl MockUpstream {
    async fn start(initial_targets: Vec<Value>) -> Self {
        let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let addr = listener.local_addr().unwrap();
        let ws_path = "/devtools/browser/mock-upstream-id";
        let ws_url = format!("ws://127.0.0.1:{}{}", addr.port(), ws_path);
        let http_url = format!("http://127.0.0.1:{}/json/version", addr.port());

        let ws_connections = Arc::new(AtomicUsize::new(0));
        let state = Arc::new(Mutex::new(MockUpstreamState {
            targets: initial_targets,
            recorded: Vec::new(),
            next_session: 1,
            next_ctx: 1,
            next_target: 100,
            session_to_target: HashMap::new(),
            emit_attached_event_before_response: true,
        }));

        let (event_tx, event_rx) = mpsc::unbounded_channel::<Value>();
        let event_rx = Arc::new(tokio::sync::Mutex::new(event_rx));
        let (close_upstream_tx, close_upstream_rx) = watch::channel(false);

        let ws_connections_bg = Arc::clone(&ws_connections);
        let state_bg = Arc::clone(&state);
        let ws_url_bg = ws_url.clone();

        tokio::spawn(async move {
            while let Ok((mut stream, _)) = listener.accept().await {
                let ws_connections = Arc::clone(&ws_connections_bg);
                let state = Arc::clone(&state_bg);
                let ws_url = ws_url_bg.clone();
                let event_rx = Arc::clone(&event_rx);
                let mut close_rx = close_upstream_rx.clone();

                tokio::spawn(async move {
                    let Ok(Some(req)) = read_http_request(&mut stream).await else {
                        return;
                    };

                    if !req.is_websocket_upgrade() {
                        if req.path == "/json/version" {
                            let body = json!({
                                "Browser": "Brave/138.0.0.0",
                                "Protocol-Version": "1.3",
                                "User-Agent": "MockBrave/138",
                                "V8-Version": "13.8.0",
                                "WebKit-Version": "537.36",
                                "webSocketDebuggerUrl": ws_url,
                            })
                            .to_string();
                            let _ = write_json_response(&mut stream, 200, "OK", &body, false).await;
                        } else {
                            let _ = write_json_response(&mut stream, 404, "Not Found", "{}", false)
                                .await;
                        }
                        return;
                    }

                    ws_connections.fetch_add(1, Ordering::SeqCst);
                    let prefixed = PrefixedStream::new(req.raw, stream);
                    let Ok(ws) = tokio_tungstenite::accept_async(prefixed).await else {
                        return;
                    };
                    let (mut sink, mut ws_stream) = ws.split();
                    let mut ev_rx = event_rx.lock().await;

                    loop {
                        tokio::select! {
                            changed = close_rx.changed() => {
                                if changed.is_err() || *close_rx.borrow() {
                                    let _ = sink.send(Message::Close(None)).await;
                                    break;
                                }
                            }
                            Some(ev) = ev_rx.recv() => {
                                if sink.send(Message::Text(ev.to_string().into())).await.is_err() {
                                    break;
                                }
                            }
                            frame = ws_stream.next() => {
                                match frame {
                                    Some(Ok(Message::Text(txt))) => {
                                        let Ok(val) = serde_json::from_str::<Value>(&txt) else {
                                            continue;
                                        };
                                        let Some(id) = val.get("id").and_then(Value::as_u64) else {
                                            continue;
                                        };
                                        let method = val
                                            .get("method")
                                            .and_then(Value::as_str)
                                            .unwrap_or("")
                                            .to_string();
                                        let params = val
                                            .get("params")
                                            .cloned()
                                            .unwrap_or_else(|| json!({}));
                                        let session_id = val
                                            .get("sessionId")
                                            .and_then(Value::as_str)
                                            .map(str::to_string);

                                        let mut out_frames: Vec<Value> = Vec::new();
                                        {
                                            let mut st = state.lock().unwrap();
                                            st.recorded.push(RecordedCommand {
                                                id,
                                                method: method.clone(),
                                                params: params.clone(),
                                                session_id: session_id.clone(),
                                            });

                                            match method.as_str() {
                                                "Browser.getVersion" => {
                                                    out_frames.push(json!({
                                                        "id": id,
                                                        "result": {
                                                            "protocolVersion": "1.3",
                                                            "product": "Brave/138.0.0.0",
                                                            "revision": "@mockrev",
                                                            "userAgent": "MockBrave/138",
                                                            "jsVersion": "13.8.0"
                                                        }
                                                    }));
                                                }
                                                "Target.setDiscoverTargets" => {
                                                    out_frames.push(json!({
                                                        "id": id,
                                                        "result": {}
                                                    }));
                                                }
                                                "Target.getTargets" => {
                                                    out_frames.push(json!({
                                                        "id": id,
                                                        "result": {
                                                            "targetInfos": st.targets.clone()
                                                        }
                                                    }));
                                                }
                                                "Target.attachToTarget" => {
                                                    let tid = params
                                                        .get("targetId")
                                                        .and_then(Value::as_str)
                                                        .unwrap_or("")
                                                        .to_string();
                                                    let sid = format!("S-{}", st.next_session);
                                                    st.next_session += 1;
                                                    st.session_to_target
                                                        .insert(sid.clone(), tid.clone());
                                                    let tinfo = st
                                                        .targets
                                                        .iter()
                                                        .find(|t| {
                                                            t.get("targetId").and_then(Value::as_str)
                                                                == Some(tid.as_str())
                                                        })
                                                        .cloned()
                                                        .unwrap_or_else(|| {
                                                            json!({
                                                                "targetId": tid,
                                                                "type": "page",
                                                                "title": "",
                                                                "url": "about:blank"
                                                            })
                                                        });
                                                    if st.emit_attached_event_before_response {
                                                        let mut ev = json!({
                                                            "method": "Target.attachedToTarget",
                                                            "params": {
                                                                "sessionId": sid,
                                                                "targetInfo": tinfo,
                                                                "waitingForDebugger": false
                                                            }
                                                        });
                                                        if let Some(ref outer) = session_id {
                                                            ev["sessionId"] = json!(outer);
                                                        }
                                                        out_frames.push(ev);
                                                    }
                                                    let mut resp = json!({
                                                        "id": id,
                                                        "result": { "sessionId": sid }
                                                    });
                                                    if let Some(ref outer) = session_id {
                                                        resp["sessionId"] = json!(outer);
                                                    }
                                                    out_frames.push(resp);
                                                }
                                                "Target.detachFromTarget" => {
                                                    let sid = params
                                                        .get("sessionId")
                                                        .and_then(Value::as_str)
                                                        .unwrap_or("")
                                                        .to_string();
                                                    st.session_to_target.remove(&sid);
                                                    out_frames.push(json!({
                                                        "id": id,
                                                        "result": {}
                                                    }));
                                                }
                                                "Target.createBrowserContext" => {
                                                    let ctx = format!("CTX-{}", st.next_ctx);
                                                    st.next_ctx += 1;
                                                    out_frames.push(json!({
                                                        "id": id,
                                                        "result": { "browserContextId": ctx }
                                                    }));
                                                }
                                                "Target.disposeBrowserContext" => {
                                                    out_frames.push(json!({
                                                        "id": id,
                                                        "result": {}
                                                    }));
                                                }
                                                "Target.createTarget" => {
                                                    let tid = format!("T-{}", st.next_target);
                                                    st.next_target += 1;
                                                    let url = params
                                                        .get("url")
                                                        .and_then(Value::as_str)
                                                        .unwrap_or("about:blank")
                                                        .to_string();
                                                    let info = json!({
                                                        "targetId": tid,
                                                        "type": "page",
                                                        "title": "New Tab",
                                                        "url": url,
                                                        "attached": false
                                                    });
                                                    st.targets.push(info);
                                                    out_frames.push(json!({
                                                        "id": id,
                                                        "result": { "targetId": tid }
                                                    }));
                                                }
                                                "Runtime.evaluate" => {
                                                    let expr = params
                                                        .get("expression")
                                                        .and_then(Value::as_str)
                                                        .unwrap_or("");
                                                    let mut resp = json!({
                                                        "id": id,
                                                        "result": {
                                                            "result": {
                                                                "type": "string",
                                                                "value": format!("eval:{expr}:sid={}", session_id.as_deref().unwrap_or("none"))
                                                            }
                                                        }
                                                    });
                                                    if let Some(ref sid) = session_id {
                                                        resp["sessionId"] = json!(sid);
                                                    }
                                                    out_frames.push(resp);
                                                }
                                                _ => {
                                                    let mut resp = json!({
                                                        "id": id,
                                                        "result": { "echoMethod": method }
                                                    });
                                                    if let Some(ref sid) = session_id {
                                                        resp["sessionId"] = json!(sid);
                                                    }
                                                    out_frames.push(resp);
                                                }
                                            }
                                        }

                                        for frame in out_frames {
                                            if sink.send(Message::Text(frame.to_string().into())).await.is_err() {
                                                break;
                                            }
                                        }
                                    }
                                    Some(Ok(Message::Close(_))) | None | Some(Err(_)) => break,
                                    _ => {}
                                }
                            }
                        }
                    }
                });
            }
        });

        Self {
            addr,
            ws_url,
            http_url,
            ws_connections,
            state,
            event_tx,
            close_upstream_tx,
        }
    }

    fn emit_event(&self, ev: Value) {
        let _ = self.event_tx.send(ev);
    }

    fn recorded(&self) -> Vec<RecordedCommand> {
        self.state.lock().unwrap().recorded.clone()
    }

    fn ws_connection_count(&self) -> usize {
        self.ws_connections.load(Ordering::SeqCst)
    }

    fn force_close(&self) {
        let _ = self.close_upstream_tx.send(true);
    }
}

fn temp_state_path(label: &str) -> PathBuf {
    std::env::temp_dir()
        .join(format!("cdp-relay-int-{label}-{}", random_hex(6).unwrap()))
        .join("state.json")
}

async fn start_test_relay(mut cfg: Config) -> (RunningRelay, watch::Sender<bool>, PathBuf) {
    let state_path = temp_state_path("run");
    cfg.port = 0;
    cfg.state_file = Some(state_path.clone());
    let (shutdown_tx, shutdown_rx) = watch::channel(false);
    let relay = start_relay_with_discovery(
        cfg,
        Vec::new(),
        "http://127.0.0.1:1/json/version".to_string(),
        shutdown_rx,
    )
    .await
    .expect("relay should start");
    (relay, shutdown_tx, state_path)
}

async fn raw_http(addr: SocketAddr, request: &str) -> (u16, String) {
    let mut stream = TcpStream::connect(addr).await.unwrap();
    stream.write_all(request.as_bytes()).await.unwrap();
    let mut buf = Vec::new();
    stream.read_to_end(&mut buf).await.unwrap();
    let text = String::from_utf8_lossy(&buf).to_string();
    let (head, body) = text.split_once("\r\n\r\n").unwrap_or((&text, ""));
    let status: u16 = head
        .lines()
        .next()
        .unwrap()
        .split_whitespace()
        .nth(1)
        .unwrap()
        .parse()
        .unwrap();
    (status, body.to_string())
}

type ClientWs = tokio_tungstenite::WebSocketStream<tokio_tungstenite::MaybeTlsStream<TcpStream>>;

async fn connect_client_ws(url: &str, headers: &[(&str, &str)]) -> ClientWs {
    let mut req = url.into_client_request().unwrap();
    for (k, v) in headers {
        req.headers_mut().insert(
            tokio_tungstenite::tungstenite::http::header::HeaderName::from_bytes(k.as_bytes())
                .unwrap(),
            HeaderValue::from_str(v).unwrap(),
        );
    }
    let (ws, _) = tokio_tungstenite::connect_async(req).await.unwrap();
    ws
}

async fn send_cdp(ws: &mut ClientWs, msg: Value) {
    ws.send(Message::Text(msg.to_string().into()))
        .await
        .unwrap();
}

async fn recv_json(ws: &mut ClientWs) -> Value {
    let frame = tokio::time::timeout(Duration::from_secs(3), ws.next())
        .await
        .expect("timed out waiting for WS frame")
        .expect("WS stream ended")
        .expect("WS frame error");
    match frame {
        Message::Text(txt) => serde_json::from_str(&txt).unwrap(),
        other => panic!("expected text frame, got {other:?}"),
    }
}

async fn recv_response_for_id(ws: &mut ClientWs, expected_id: u64) -> (Value, Vec<Value>) {
    let mut events = Vec::new();
    loop {
        let msg = recv_json(ws).await;
        if msg.get("id").and_then(Value::as_u64) == Some(expected_id) {
            return (msg, events);
        }
        events.push(msg);
    }
}

async fn expect_no_frame(ws: &mut ClientWs, wait_ms: u64) {
    let res = tokio::time::timeout(Duration::from_millis(wait_ms), ws.next()).await;
    assert!(res.is_err(), "expected no WS frame, got {res:?}");
}

#[tokio::test]
async fn concurrent_clients_id_and_session_isolation_single_upstream() {
    let upstream = MockUpstream::start(vec![
        json!({
            "targetId": "T1",
            "type": "page",
            "title": "Tab One",
            "url": "https://example.com/one"
        }),
        json!({
            "targetId": "T2",
            "type": "page",
            "title": "Tab Two",
            "url": "https://example.com/two"
        }),
    ])
    .await;

    let cfg = Config {
        chrome: Some(upstream.ws_url.clone()),
        ..Config::default()
    };
    let (relay, shutdown_tx, state_path) = start_test_relay(cfg).await;
    let tok = relay.state.token.clone().unwrap();
    let ws_url = format!("{}?token={tok}", relay.state.ws_url);

    let mut c1 = connect_client_ws(&ws_url, &[]).await;
    let mut c2 = connect_client_ws(&ws_url, &[]).await;

    // Verify only ONE upstream WebSocket connection was opened despite two clients.
    assert_eq!(upstream.ws_connection_count(), 1);

    // Both clients attach to the SAME target T1 using the SAME JSON-RPC id: 1.
    send_cdp(
        &mut c1,
        json!({"id": 1, "method": "Target.attachToTarget", "params": {"targetId": "T1", "flatten": true}}),
    )
    .await;
    send_cdp(
        &mut c2,
        json!({"id": 1, "method": "Target.attachToTarget", "params": {"targetId": "T1", "flatten": true}}),
    )
    .await;

    let (r1, _ev1) = recv_response_for_id(&mut c1, 1).await;
    let (r2, _ev2) = recv_response_for_id(&mut c2, 1).await;
    let s1 = r1["result"]["sessionId"].as_str().unwrap().to_string();
    let s2 = r2["result"]["sessionId"].as_str().unwrap().to_string();
    assert_ne!(s1, s2, "concurrent clients must get distinct sessionIds");

    // Both clients send concurrent commands with colliding JSON-RPC id: 2 on their own sessions.
    send_cdp(
        &mut c1,
        json!({"id": 2, "method": "Runtime.evaluate", "params": {"expression": "from-c1"}, "sessionId": s1}),
    )
    .await;
    send_cdp(
        &mut c2,
        json!({"id": 2, "method": "Runtime.evaluate", "params": {"expression": "from-c2"}, "sessionId": s2}),
    )
    .await;

    let (e1, _) = recv_response_for_id(&mut c1, 2).await;
    let (e2, _) = recv_response_for_id(&mut c2, 2).await;
    assert_eq!(e1["id"], json!(2));
    assert_eq!(e2["id"], json!(2));
    assert_eq!(e1["sessionId"], json!(s1));
    assert_eq!(e2["sessionId"], json!(s2));
    assert_eq!(
        e1["result"]["result"]["value"],
        json!(format!("eval:from-c1:sid={s1}"))
    );
    assert_eq!(
        e2["result"]["result"]["value"],
        json!(format!("eval:from-c2:sid={s2}"))
    );

    // Verify upstream saw distinct remapped JSON-RPC IDs for the two colliding id:2 commands.
    let eval_ids: Vec<u64> = upstream
        .recorded()
        .into_iter()
        .filter(|c| c.method == "Runtime.evaluate")
        .map(|c| c.id)
        .collect();
    assert_eq!(eval_ids.len(), 2);
    assert_ne!(eval_ids[0], eval_ids[1]);

    // Session-scoped event on s1 must be delivered ONLY to c1, never c2.
    upstream.emit_event(json!({
        "method": "Page.loadEventFired",
        "params": { "timestamp": 123.45 },
        "sessionId": s1
    }));
    let ev_c1 = recv_json(&mut c1).await;
    assert_eq!(ev_c1["method"], json!("Page.loadEventFired"));
    assert_eq!(ev_c1["sessionId"], json!(s1));
    expect_no_frame(&mut c2, 120).await;

    // Client 2 attempting to use Client 1's sessionId must be rejected and never reach upstream.
    let before_count = upstream.recorded().len();
    send_cdp(
        &mut c2,
        json!({"id": 3, "method": "Runtime.evaluate", "params": {"expression": "hijack"}, "sessionId": s1}),
    )
    .await;
    let (hijack_resp, _) = recv_response_for_id(&mut c2, 3).await;
    assert_eq!(hijack_resp["error"]["code"], json!(-32001));
    assert_eq!(upstream.recorded().len(), before_count);

    // Client 2 attempting to detach Client 1's sessionId must also be rejected.
    send_cdp(
        &mut c2,
        json!({"id": 4, "method": "Target.detachFromTarget", "params": {"sessionId": s1}}),
    )
    .await;
    let (detach_hijack, _) = recv_response_for_id(&mut c2, 4).await;
    assert_eq!(detach_hijack["error"]["code"], json!(-32001));
    assert_eq!(upstream.recorded().len(), before_count);

    // Verify status endpoint counts 2 clients and 2 sessions.
    let (status_code, status_body) = raw_http(
        relay.bound_addr,
        &format!(
            "GET /cdp-relay/status HTTP/1.1\r\nHost: 127.0.0.1:{}\r\nAuthorization: Bearer {tok}\r\n\r\n",
            relay.bound_addr.port()
        ),
    )
    .await;
    assert_eq!(status_code, 200);
    let status_json: Value = serde_json::from_str(&status_body).unwrap();
    assert_eq!(status_json["ok"], json!(true));
    assert_eq!(status_json["clients"], json!(2));
    assert_eq!(status_json["sessions"], json!(2));

    let _ = shutdown_tx.send(true);
    relay.handle.await.unwrap().unwrap();
    assert!(
        !state_path.exists(),
        "state.json should be removed on clean shutdown"
    );
    let _ = std::fs::remove_dir_all(state_path.parent().unwrap());
}

#[tokio::test]
async fn host_origin_and_bearer_token_enforcement() {
    let upstream = MockUpstream::start(vec![json!({
        "targetId": "T1",
        "type": "page",
        "title": "Example",
        "url": "https://example.com"
    })])
    .await;

    let cfg = Config {
        chrome: Some(upstream.ws_url.clone()),
        ..Config::default()
    };
    let (relay, shutdown_tx, state_path) = start_test_relay(cfg).await;
    let port = relay.bound_addr.port();
    let tok = relay.state.token.clone().unwrap();

    // Verify state.json on disk has 0600 permissions and valid fields.
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let dir_mode = std::fs::metadata(state_path.parent().unwrap())
            .unwrap()
            .permissions()
            .mode()
            & 0o777;
        let file_mode = std::fs::metadata(&state_path).unwrap().permissions().mode() & 0o777;
        assert_eq!(dir_mode, 0o700);
        assert_eq!(file_mode, 0o600);
    }
    let disk_state: RelayStateFile =
        serde_json::from_str(&std::fs::read_to_string(&state_path).unwrap()).unwrap();
    assert_eq!(disk_state.token.as_deref(), Some(tok.as_str()));
    assert_eq!(disk_state.port, port);

    // 1. Non-loopback Host -> 421 Misdirected Request.
    let (code, _) = raw_http(
        relay.bound_addr,
        &format!("GET /json/version?token={tok} HTTP/1.1\r\nHost: evil.example:{port}\r\n\r\n"),
    )
    .await;
    assert_eq!(code, 421);

    let (code, _) = raw_http(
        relay.bound_addr,
        &format!(
            "GET /devtools/browser/test?token={tok} HTTP/1.1\r\nHost: 127.0.0.1.evil.example:{port}\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\r\n"
        ),
    )
    .await;
    assert_eq!(code, 421);

    // 2. Origin header present -> 403 Forbidden (both HTTP and WS upgrade).
    let (code, _) = raw_http(
        relay.bound_addr,
        &format!(
            "GET /json/version?token={tok} HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\nOrigin: https://evil.example\r\n\r\n"
        ),
    )
    .await;
    assert_eq!(code, 403);

    let (code, _) = raw_http(
        relay.bound_addr,
        &format!(
            "GET /devtools/browser/test?token={tok} HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\nOrigin: http://localhost:3000\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\r\n"
        ),
    )
    .await;
    assert_eq!(code, 403);

    // 3. Missing or wrong token -> 401 Unauthorized.
    let (code, _) = raw_http(
        relay.bound_addr,
        &format!("GET /json/version HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\n\r\n"),
    )
    .await;
    assert_eq!(code, 401);

    let (code, _) = raw_http(
        relay.bound_addr,
        &format!(
            "GET /json/version HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\nAuthorization: Bearer wrong-token\r\n\r\n"
        ),
    )
    .await;
    assert_eq!(code, 401);

    let (code, _) = raw_http(
        relay.bound_addr,
        &format!(
            "GET /devtools/browser/test HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\r\n"
        ),
    )
    .await;
    assert_eq!(code, 401);

    // 4. All three valid auth methods succeed.
    let (code, body) = raw_http(
        relay.bound_addr,
        &format!("GET /json/version?token={tok} HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\n\r\n"),
    )
    .await;
    assert_eq!(code, 200);
    let ver_q: Value = serde_json::from_str(&body).unwrap();
    assert_eq!(ver_q["Browser"], json!("Brave/138.0.0.0"));
    assert!(ver_q["webSocketDebuggerUrl"]
        .as_str()
        .unwrap()
        .contains(&format!("?token={tok}")));

    let (code, body) = raw_http(
        relay.bound_addr,
        &format!(
            "GET /json/version HTTP/1.1\r\nHost: localhost:{port}\r\nAuthorization: Bearer {tok}\r\n\r\n"
        ),
    )
    .await;
    assert_eq!(code, 200);
    let ver_h: Value = serde_json::from_str(&body).unwrap();
    assert!(!ver_h["webSocketDebuggerUrl"]
        .as_str()
        .unwrap()
        .contains("?token="));

    let (code, _) = raw_http(
        relay.bound_addr,
        &format!(
            "GET /cdp-relay/status HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\nX-CDP-Relay-Token: {tok}\r\n\r\n"
        ),
    )
    .await;
    assert_eq!(code, 200);

    // WebSocket via Authorization: Bearer and x-cdp-relay-token headers succeed.
    let _ws_bearer = connect_client_ws(
        &relay.state.ws_url,
        &[("Authorization", &format!("Bearer {tok}"))],
    )
    .await;
    let _ws_hdr = connect_client_ws(&relay.state.ws_url, &[("x-cdp-relay-token", &tok)]).await;

    let _ = shutdown_tx.send(true);
    relay.handle.await.unwrap().unwrap();
    let _ = std::fs::remove_dir_all(state_path.parent().unwrap());
}

#[tokio::test]
async fn no_focus_and_emulate_focus_policies() {
    let upstream = MockUpstream::start(vec![json!({
        "targetId": "T1",
        "type": "page",
        "title": "Main",
        "url": "https://example.com"
    })])
    .await;

    let cfg = Config {
        chrome: Some(upstream.ws_url.clone()),
        no_focus: true,
        emulate_focus: true,
        no_token: true,
        ..Config::default()
    };
    let (relay, shutdown_tx, state_path) = start_test_relay(cfg).await;
    let mut c1 = connect_client_ws(&relay.state.ws_url, &[]).await;

    // 1. Target.createTarget without newWindow forces background: true (even if background: false sent).
    send_cdp(
        &mut c1,
        json!({"id": 1, "method": "Target.createTarget", "params": {"url": "https://example.com/bg", "background": false}}),
    )
    .await;
    let (r1, _) = recv_response_for_id(&mut c1, 1).await;
    assert!(r1["result"]["targetId"].is_string());

    // 2. Target.createTarget with newWindow: true does NOT force background: true.
    send_cdp(
        &mut c1,
        json!({"id": 2, "method": "Target.createTarget", "params": {"url": "https://example.com/win", "newWindow": true}}),
    )
    .await;
    let (r2, _) = recv_response_for_id(&mut c1, 2).await;
    assert!(r2["result"]["targetId"].is_string());

    // 3. Target.activateTarget returns {} without touching upstream.
    send_cdp(
        &mut c1,
        json!({"id": 3, "method": "Target.activateTarget", "params": {"targetId": "T1"}}),
    )
    .await;
    let (r3, _) = recv_response_for_id(&mut c1, 3).await;
    assert_eq!(r3["result"], json!({}));

    // 4. Attach to T1 -> triggers internal Emulation.setFocusEmulationEnabled(true)
    // and Page.bringToFront returns {} without touching upstream.
    send_cdp(
        &mut c1,
        json!({"id": 4, "method": "Target.attachToTarget", "params": {"targetId": "T1", "flatten": true}}),
    )
    .await;
    let (r4, _) = recv_response_for_id(&mut c1, 4).await;
    let sid = r4["result"]["sessionId"].as_str().unwrap().to_string();

    send_cdp(
        &mut c1,
        json!({"id": 5, "method": "Page.bringToFront", "params": {}, "sessionId": sid}),
    )
    .await;
    let (r5, _) = recv_response_for_id(&mut c1, 5).await;
    assert_eq!(r5["result"], json!({}));
    assert_eq!(r5["sessionId"], json!(sid));

    // Allow internal Emulation.setFocusEmulationEnabled to reach upstream.
    tokio::time::sleep(Duration::from_millis(50)).await;
    let rec = upstream.recorded();

    let creates: Vec<&RecordedCommand> = rec
        .iter()
        .filter(|c| c.method == "Target.createTarget")
        .collect();
    assert_eq!(creates.len(), 2);
    assert_eq!(creates[0].params["background"], json!(true));
    assert_eq!(creates[1].params["newWindow"], json!(true));
    assert!(creates[1].params.get("background").is_none());

    assert!(
        !rec.iter().any(|c| c.method == "Target.activateTarget"),
        "Target.activateTarget must not reach upstream under --no-focus"
    );
    assert!(
        !rec.iter().any(|c| c.method == "Page.bringToFront"),
        "Page.bringToFront must not reach upstream under --no-focus"
    );

    let focus_emul: Vec<&RecordedCommand> = rec
        .iter()
        .filter(|c| c.method == "Emulation.setFocusEmulationEnabled")
        .collect();
    assert_eq!(focus_emul.len(), 1);
    assert_eq!(focus_emul[0].session_id.as_deref(), Some(sid.as_str()));
    assert_eq!(focus_emul[0].params["enabled"], json!(true));

    let _ = shutdown_tx.send(true);
    relay.handle.await.unwrap().unwrap();
    let _ = std::fs::remove_dir_all(state_path.parent().unwrap());
}

#[tokio::test]
async fn url_include_and_exclude_filtering_across_all_surfaces() {
    let upstream = MockUpstream::start(vec![
        json!({
            "targetId": "T-ALLOW",
            "type": "page",
            "title": "Docs",
            "url": "https://docs.example.com/guide"
        }),
        json!({
            "targetId": "T-EXCL",
            "type": "page",
            "title": "Bank",
            "url": "https://bank.example.com/accounts"
        }),
        json!({
            "targetId": "T-HTTP",
            "type": "page",
            "title": "Plain HTTP",
            "url": "http://docs.example.com/old"
        }),
    ])
    .await;

    let cfg = Config {
        chrome: Some(upstream.ws_url.clone()),
        include_urls: vec![r"^https://".to_string()],
        exclude_urls: vec![r"bank\.example\.com".to_string()],
        ..Config::default()
    };
    let (relay, shutdown_tx, state_path) = start_test_relay(cfg).await;
    let port = relay.bound_addr.port();
    let tok = relay.state.token.clone().unwrap();

    // 1. GET /json/list exposes ONLY T-ALLOW.
    let (code, body) = raw_http(
        relay.bound_addr,
        &format!("GET /json/list HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\nAuthorization: Bearer {tok}\r\n\r\n"),
    )
    .await;
    assert_eq!(code, 200);
    let list: Vec<Value> = serde_json::from_str(&body).unwrap();
    assert_eq!(list.len(), 1);
    assert_eq!(list[0]["id"], json!("T-ALLOW"));

    // 2. Direct page WS upgrade to excluded target is rejected with 403.
    let (code, _) = raw_http(
        relay.bound_addr,
        &format!(
            "GET /devtools/page/T-EXCL?token={tok} HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\r\n"
        ),
    )
    .await;
    assert_eq!(code, 403);

    let mut c1 = connect_client_ws(&format!("{}?token={tok}", relay.state.ws_url), &[]).await;

    // 3. Target.getTargets returns ONLY T-ALLOW.
    send_cdp(
        &mut c1,
        json!({"id": 1, "method": "Target.getTargets", "params": {}}),
    )
    .await;
    let (r1, _) = recv_response_for_id(&mut c1, 1).await;
    let infos = r1["result"]["targetInfos"].as_array().unwrap();
    assert_eq!(infos.len(), 1);
    assert_eq!(infos[0]["targetId"], json!("T-ALLOW"));

    // 4. Target.setDiscoverTargets emits ONLY T-ALLOW.
    send_cdp(
        &mut c1,
        json!({"id": 2, "method": "Target.setDiscoverTargets", "params": {"discover": true}}),
    )
    .await;
    let (_r2, evs) = recv_response_for_id(&mut c1, 2).await;
    assert_eq!(evs.len(), 1);
    assert_eq!(evs[0]["method"], json!("Target.targetCreated"));
    assert_eq!(evs[0]["params"]["targetInfo"]["targetId"], json!("T-ALLOW"));

    // 5. Upstream targetCreated for excluded URL is suppressed.
    upstream.emit_event(json!({
        "method": "Target.targetCreated",
        "params": {
            "targetInfo": {
                "targetId": "T-BANK-2",
                "type": "page",
                "title": "Bank 2",
                "url": "https://bank.example.com/wire"
            }
        }
    }));
    expect_no_frame(&mut c1, 120).await;

    // 6. T-ALLOW navigating to an excluded URL sends targetDestroyed to discovering clients.
    upstream.emit_event(json!({
        "method": "Target.targetInfoChanged",
        "params": {
            "targetInfo": {
                "targetId": "T-ALLOW",
                "type": "page",
                "title": "Bank Redirect",
                "url": "https://bank.example.com/redirect"
            }
        }
    }));
    let destroyed = recv_json(&mut c1).await;
    assert_eq!(destroyed["method"], json!("Target.targetDestroyed"));
    assert_eq!(destroyed["params"]["targetId"], json!("T-ALLOW"));

    // 7. Target.attachToTarget on excluded target is rejected without reaching upstream.
    let before = upstream.recorded().len();
    send_cdp(
        &mut c1,
        json!({"id": 3, "method": "Target.attachToTarget", "params": {"targetId": "T-EXCL", "flatten": true}}),
    )
    .await;
    let (r3, _) = recv_response_for_id(&mut c1, 3).await;
    assert_eq!(r3["error"]["code"], json!(-32000));
    assert_eq!(upstream.recorded().len(), before);

    let _ = shutdown_tx.send(true);
    relay.handle.await.unwrap().unwrap();
    let _ = std::fs::remove_dir_all(state_path.parent().unwrap());
}

#[tokio::test]
async fn browser_close_blocking_and_client_disconnect_cleanup() {
    let upstream = MockUpstream::start(vec![json!({
        "targetId": "T1",
        "type": "page",
        "title": "Shared Tab",
        "url": "https://example.com"
    })])
    .await;

    let cfg = Config {
        chrome: Some(upstream.ws_url.clone()),
        no_token: true,
        ..Config::default()
    };
    let (relay, shutdown_tx, state_path) = start_test_relay(cfg).await;

    let mut c1 = connect_client_ws(&relay.state.ws_url, &[]).await;
    let mut c2 = connect_client_ws(&relay.state.ws_url, &[]).await;

    // Client 1 sends Browser.close -> returns {}, never forwarded to upstream!
    send_cdp(
        &mut c1,
        json!({"id": 1, "method": "Browser.close", "params": {}}),
    )
    .await;
    let (close_resp, _) = recv_response_for_id(&mut c1, 1).await;
    assert_eq!(close_resp["result"], json!({}));
    assert!(
        !upstream
            .recorded()
            .iter()
            .any(|c| c.method == "Browser.close"),
        "Browser.close must never be forwarded upstream"
    );

    // Both clients create a browser context and attach to T1.
    send_cdp(
        &mut c1,
        json!({"id": 2, "method": "Target.createBrowserContext", "params": {}}),
    )
    .await;
    let (r_ctx1, _) = recv_response_for_id(&mut c1, 2).await;
    let ctx1 = r_ctx1["result"]["browserContextId"]
        .as_str()
        .unwrap()
        .to_string();

    send_cdp(
        &mut c2,
        json!({"id": 2, "method": "Target.createBrowserContext", "params": {}}),
    )
    .await;
    let (r_ctx2, _) = recv_response_for_id(&mut c2, 2).await;
    let ctx2 = r_ctx2["result"]["browserContextId"]
        .as_str()
        .unwrap()
        .to_string();
    assert_ne!(ctx1, ctx2);

    // Client 2 cannot dispose Client 1's browser context.
    send_cdp(
        &mut c2,
        json!({"id": 3, "method": "Target.disposeBrowserContext", "params": {"browserContextId": ctx1}}),
    )
    .await;
    let (r_bad_dispose, _) = recv_response_for_id(&mut c2, 3).await;
    assert!(r_bad_dispose.get("error").is_some());

    send_cdp(
        &mut c1,
        json!({"id": 4, "method": "Target.attachToTarget", "params": {"targetId": "T1", "flatten": true}}),
    )
    .await;
    let (r_s1, _) = recv_response_for_id(&mut c1, 4).await;
    let s1 = r_s1["result"]["sessionId"].as_str().unwrap().to_string();

    send_cdp(
        &mut c2,
        json!({"id": 4, "method": "Target.attachToTarget", "params": {"targetId": "T1", "flatten": true}}),
    )
    .await;
    let (r_s2, _) = recv_response_for_id(&mut c2, 4).await;
    let s2 = r_s2["result"]["sessionId"].as_str().unwrap().to_string();

    // Disconnect Client 1 -> relay detaches S1 and disposes CTX-1, leaving S2 and CTX-2 intact.
    let _ = c1.close(None).await;
    drop(c1);

    let deadline = tokio::time::Instant::now() + Duration::from_secs(2);
    loop {
        let rec = upstream.recorded();
        let detached_s1 = rec
            .iter()
            .any(|c| c.method == "Target.detachFromTarget" && c.params["sessionId"] == json!(s1));
        let disposed_ctx1 = rec.iter().any(|c| {
            c.method == "Target.disposeBrowserContext"
                && c.params["browserContextId"] == json!(ctx1)
        });
        if detached_s1 && disposed_ctx1 {
            break;
        }
        assert!(
            tokio::time::Instant::now() < deadline,
            "timed out waiting for disconnect cleanup; recorded={rec:?}"
        );
        tokio::time::sleep(Duration::from_millis(20)).await;
    }

    let rec = upstream.recorded();
    assert!(
        !rec.iter()
            .any(|c| c.method == "Target.detachFromTarget" && c.params["sessionId"] == json!(s2)),
        "Client 2's session must NOT be detached when Client 1 disconnects"
    );
    assert!(
        !rec.iter().any(|c| {
            c.method == "Target.disposeBrowserContext"
                && c.params["browserContextId"] == json!(ctx2)
        }),
        "Client 2's browser context must NOT be disposed when Client 1 disconnects"
    );

    // Client 2 still works cleanly on s2.
    send_cdp(
        &mut c2,
        json!({"id": 5, "method": "Runtime.evaluate", "params": {"expression": "still-alive"}, "sessionId": s2}),
    )
    .await;
    let (r_alive, _) = recv_response_for_id(&mut c2, 5).await;
    assert_eq!(
        r_alive["result"]["result"]["value"],
        json!(format!("eval:still-alive:sid={s2}"))
    );

    let _ = shutdown_tx.send(true);
    relay.handle.await.unwrap().unwrap();
    let _ = std::fs::remove_dir_all(state_path.parent().unwrap());
}

#[tokio::test]
async fn set_auto_attach_multiplexed_and_page_ws_endpoint() {
    let upstream = MockUpstream::start(vec![json!({
        "targetId": "T-PAGE",
        "type": "page",
        "title": "App",
        "url": "https://app.example.com"
    })])
    .await;

    let cfg = Config {
        chrome: Some(upstream.ws_url.clone()),
        no_token: true,
        ..Config::default()
    };
    let (relay, shutdown_tx, state_path) = start_test_relay(cfg).await;

    // Two browser clients both call Target.setAutoAttach concurrently; each gets its own session.
    let mut c1 = connect_client_ws(&relay.state.ws_url, &[]).await;
    let mut c2 = connect_client_ws(&relay.state.ws_url, &[]).await;

    send_cdp(
        &mut c1,
        json!({"id": 1, "method": "Target.setAutoAttach", "params": {"autoAttach": true, "waitForDebuggerOnStart": false, "flatten": true}}),
    )
    .await;
    let (_r1, ev1) = recv_response_for_id(&mut c1, 1).await;
    assert_eq!(ev1.len(), 1);
    assert_eq!(ev1[0]["method"], json!("Target.attachedToTarget"));
    let s1 = ev1[0]["params"]["sessionId"].as_str().unwrap().to_string();

    send_cdp(
        &mut c2,
        json!({"id": 1, "method": "Target.setAutoAttach", "params": {"autoAttach": true, "waitForDebuggerOnStart": false, "flatten": true}}),
    )
    .await;
    let (_r2, ev2) = recv_response_for_id(&mut c2, 1).await;
    assert_eq!(ev2.len(), 1);
    assert_eq!(ev2[0]["method"], json!("Target.attachedToTarget"));
    let s2 = ev2[0]["params"]["sessionId"].as_str().unwrap().to_string();
    assert_ne!(s1, s2);

    // Page-level endpoint /devtools/page/T-PAGE injects & strips sessionId transparently.
    let page_url = format!(
        "ws://127.0.0.1:{}/devtools/page/T-PAGE",
        relay.bound_addr.port()
    );
    let mut page_ws = connect_client_ws(&page_url, &[]).await;
    send_cdp(
        &mut page_ws,
        json!({"id": 10, "method": "Runtime.evaluate", "params": {"expression": "page-direct"}}),
    )
    .await;
    let (page_resp, _) = recv_response_for_id(&mut page_ws, 10).await;
    assert!(page_resp.get("sessionId").is_none());
    assert!(page_resp["result"]["result"]["value"]
        .as_str()
        .unwrap()
        .starts_with("eval:page-direct:sid=S-"));

    let _ = shutdown_tx.send(true);
    relay.handle.await.unwrap().unwrap();
    let _ = std::fs::remove_dir_all(state_path.parent().unwrap());
}

#[tokio::test]
async fn upstream_discovery_via_http_and_devtools_active_port_and_upstream_drop_exits_error() {
    let upstream = MockUpstream::start(vec![]).await;

    // 1. Discover via --chrome http://.../json/version.
    let cfg = Config {
        chrome: Some(upstream.http_url.clone()),
        no_token: true,
        ..Config::default()
    };
    let (relay, shutdown_tx, state_path) = start_test_relay(cfg).await;
    assert_eq!(relay.state.upstream_ws_url, upstream.ws_url);
    let _ = shutdown_tx.send(true);
    relay.handle.await.unwrap().unwrap();
    let _ = std::fs::remove_dir_all(state_path.parent().unwrap());

    // 2. Discover via DevToolsActivePort (skipping stale Brave port, falling back to live Chrome).
    let config_root =
        std::env::temp_dir().join(format!("cdp-relay-cfg-{}", random_hex(6).unwrap()));
    let brave_dir = config_root.join("BraveSoftware/Brave-Browser");
    let chrome_dir = config_root.join("google-chrome");
    std::fs::create_dir_all(&brave_dir).unwrap();
    std::fs::create_dir_all(&chrome_dir).unwrap();
    // Stale closed port for Brave, live port for Chrome.
    std::fs::write(
        brave_dir.join("DevToolsActivePort"),
        "1\n/devtools/browser/stale-brave",
    )
    .unwrap();
    std::fs::write(
        chrome_dir.join("DevToolsActivePort"),
        format!(
            "{}\n/devtools/browser/mock-upstream-id",
            upstream.addr.port()
        ),
    )
    .unwrap();

    let state_path2 = temp_state_path("drop");
    let cfg2 = Config {
        port: 0,
        state_file: Some(state_path2.clone()),
        no_token: true,
        ..Config::default()
    };
    let (_shutdown_tx2, shutdown_rx2) = watch::channel(false);
    let relay2 = start_relay_with_discovery(
        cfg2,
        vec![config_root.clone()],
        "http://127.0.0.1:1/json/version".to_string(),
        shutdown_rx2,
    )
    .await
    .expect("should fall through stale Brave port to live Chrome DevToolsActivePort");
    assert_eq!(relay2.state.upstream_ws_url, upstream.ws_url);

    // 3. Dropping upstream closes the relay cleanly with an Err (so main exits non-zero)
    // and removes state.json.
    upstream.force_close();
    let exit_res = tokio::time::timeout(Duration::from_secs(3), relay2.handle)
        .await
        .expect("relay should exit promptly when upstream closes")
        .unwrap();
    assert!(exit_res.is_err(), "upstream disconnect must return Err");
    assert!(
        !state_path2.exists(),
        "state.json must be cleaned up when upstream drops"
    );

    let _ = std::fs::remove_dir_all(&config_root);
    let _ = std::fs::remove_dir_all(state_path2.parent().unwrap());
}

#[tokio::test]
async fn nested_child_sessions_discovery_isolation_and_http_fallback() {
    let upstream = MockUpstream::start(vec![json!({
        "targetId": "T-MAIN",
        "type": "page",
        "title": "Main",
        "url": "https://app.example.com/"
    })])
    .await;

    let state_path = temp_state_path("nested");
    let cfg = Config {
        port: 0,
        state_file: Some(state_path.clone()),
        no_token: true,
        exclude_urls: vec![r"bank\.example\.com".to_string()],
        ..Config::default()
    };
    let (shutdown_tx, shutdown_rx) = watch::channel(false);
    // No DevToolsActivePort dirs -> exercises fallback HTTP /json/version discovery.
    let relay = start_relay_with_discovery(cfg, Vec::new(), upstream.http_url.clone(), shutdown_rx)
        .await
        .expect("should resolve upstream via fallback HTTP /json/version");
    assert_eq!(relay.state.upstream_ws_url, upstream.ws_url);

    let mut c1 = connect_client_ws(&relay.state.ws_url, &[]).await;
    let mut c2 = connect_client_ws(&relay.state.ws_url, &[]).await;

    // Both clients enable target discovery; then c1 disables it -> c2 must STILL get events.
    send_cdp(
        &mut c1,
        json!({"id": 1, "method": "Target.setDiscoverTargets", "params": {"discover": true}}),
    )
    .await;
    let _ = recv_response_for_id(&mut c1, 1).await;

    send_cdp(
        &mut c2,
        json!({"id": 1, "method": "Target.setDiscoverTargets", "params": {"discover": true}}),
    )
    .await;
    let _ = recv_response_for_id(&mut c2, 1).await;

    send_cdp(
        &mut c1,
        json!({"id": 2, "method": "Target.setDiscoverTargets", "params": {"discover": false}}),
    )
    .await;
    let _ = recv_response_for_id(&mut c1, 2).await;

    upstream.emit_event(json!({
        "method": "Target.targetCreated",
        "params": {
            "targetInfo": {
                "targetId": "T-NEW",
                "type": "page",
                "title": "New",
                "url": "https://app.example.com/new"
            }
        }
    }));
    let c2_ev = recv_json(&mut c2).await;
    assert_eq!(c2_ev["method"], json!("Target.targetCreated"));
    assert_eq!(c2_ev["params"]["targetInfo"]["targetId"], json!("T-NEW"));
    expect_no_frame(&mut c1, 100).await;

    // Client 1 attaches to T-MAIN -> gets s1; upstream pushes nested allowed & excluded child sessions.
    send_cdp(
        &mut c1,
        json!({"id": 3, "method": "Target.attachToTarget", "params": {"targetId": "T-MAIN", "flatten": true}}),
    )
    .await;
    let (r3, _) = recv_response_for_id(&mut c1, 3).await;
    let s1 = r3["result"]["sessionId"].as_str().unwrap().to_string();

    // Excluded child iframe must be detached immediately and never forwarded to c1.
    upstream.emit_event(json!({
        "method": "Target.attachedToTarget",
        "sessionId": s1,
        "params": {
            "sessionId": "S-CHILD-EXCL",
            "targetInfo": {
                "targetId": "T-FRAME-EXCL",
                "type": "iframe",
                "title": "Secret Frame",
                "url": "https://bank.example.com/embed"
            },
            "waitingForDebugger": false
        }
    }));
    expect_no_frame(&mut c1, 100).await;
    assert!(upstream.recorded().iter().any(|c| {
        c.method == "Target.detachFromTarget" && c.params["sessionId"] == json!("S-CHILD-EXCL")
    }));

    // Allowed child iframe is registered to c1, usable by c1, blocked from c2, and cleaned up on c1 disconnect.
    upstream.emit_event(json!({
        "method": "Target.attachedToTarget",
        "sessionId": s1,
        "params": {
            "sessionId": "S-CHILD-OK",
            "targetInfo": {
                "targetId": "T-FRAME-OK",
                "type": "iframe",
                "title": "Docs Frame",
                "url": "https://app.example.com/embed"
            },
            "waitingForDebugger": false
        }
    }));
    let child_ev = recv_json(&mut c1).await;
    assert_eq!(child_ev["method"], json!("Target.attachedToTarget"));
    assert_eq!(child_ev["params"]["sessionId"], json!("S-CHILD-OK"));

    send_cdp(
        &mut c1,
        json!({"id": 4, "method": "Runtime.evaluate", "params": {"expression": "in-frame"}, "sessionId": "S-CHILD-OK"}),
    )
    .await;
    let (frame_resp, _) = recv_response_for_id(&mut c1, 4).await;
    assert_eq!(
        frame_resp["result"]["result"]["value"],
        json!("eval:in-frame:sid=S-CHILD-OK")
    );

    send_cdp(
        &mut c2,
        json!({"id": 4, "method": "Runtime.evaluate", "params": {"expression": "steal-frame"}, "sessionId": "S-CHILD-OK"}),
    )
    .await;
    let (steal_resp, _) = recv_response_for_id(&mut c2, 4).await;
    assert_eq!(steal_resp["error"]["code"], json!(-32001));

    // Disconnect c1 -> both s1 and S-CHILD-OK must be detached upstream.
    let _ = c1.close(None).await;
    drop(c1);

    let deadline = tokio::time::Instant::now() + Duration::from_secs(2);
    loop {
        let rec = upstream.recorded();
        let detached_parent = rec
            .iter()
            .any(|c| c.method == "Target.detachFromTarget" && c.params["sessionId"] == json!(s1));
        let detached_child = rec.iter().any(|c| {
            c.method == "Target.detachFromTarget" && c.params["sessionId"] == json!("S-CHILD-OK")
        });
        if detached_parent && detached_child {
            break;
        }
        assert!(
            tokio::time::Instant::now() < deadline,
            "timed out waiting for parent + child session detach"
        );
        tokio::time::sleep(Duration::from_millis(20)).await;
    }

    let _ = shutdown_tx.send(true);
    relay.handle.await.unwrap().unwrap();
    let _ = std::fs::remove_dir_all(state_path.parent().unwrap());
}
