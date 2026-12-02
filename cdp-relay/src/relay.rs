use std::collections::{HashMap, HashSet, VecDeque};
use std::net::SocketAddr;
use std::path::PathBuf;
use std::sync::Arc;
use std::time::{Duration, Instant};

use futures_util::{SinkExt, StreamExt};
use serde_json::{json, Map, Value};
use tokio::net::{TcpListener, TcpStream};
use tokio::sync::{mpsc, oneshot, watch};
use tokio::task::JoinHandle;
use tokio_tungstenite::tungstenite::Message;

use crate::cli::Config;
use crate::filter::{matches_target_filter, parse_target_filter, TargetFilterEntry, UrlFilter};
use crate::http::{
    read_http_request, validate_request_security, write_json_response, write_reject_response,
    HttpReject, PrefixedStream,
};
use crate::state::{
    default_state_file_path, now_rfc3339, random_hex, RelayStateFile, StateFileGuard,
};
use crate::upstream::{
    connect_upstream, default_config_dirs, relay_ws_config, UpstreamWs, DEFAULT_FALLBACK_HTTP_URL,
};

type ClientId = u64;

const CLIENT_OUTBOUND_CAPACITY: usize = 512;
const UPSTREAM_OUTBOUND_CAPACITY: usize = 1024;
const HUB_CHANNEL_CAPACITY: usize = 1024;

#[derive(Debug, Clone)]
pub struct RelayStatus {
    pub pid: u32,
    pub listen_addr: String,
    pub ws_url: String,
    pub upstream_connected: bool,
    pub clients: usize,
    pub sessions: usize,
    pub browser_contexts: usize,
    pub no_focus: bool,
    pub emulate_focus: bool,
    pub token_required: bool,
    pub uptime_seconds: u64,
}

#[derive(Debug, Clone)]
struct BrowserVersion {
    product: String,
    protocol_version: String,
    user_agent: String,
    js_version: String,
    revision: String,
}

impl Default for BrowserVersion {
    fn default() -> Self {
        Self {
            product: "Chrome/cdp-relay".to_string(),
            protocol_version: "1.3".to_string(),
            user_agent: "Mozilla/5.0".to_string(),
            js_version: String::new(),
            revision: String::new(),
        }
    }
}

#[derive(Debug, Clone)]
struct AutoAttachConfig {
    flatten: bool,
    filter: Option<Vec<TargetFilterEntry>>,
}

#[derive(Debug)]
enum ClientMode {
    Browser,
    Page {
        pinned_session: Option<String>,
        buffered_msgs: Vec<String>,
    },
}

#[derive(Debug)]
struct ClientState {
    tx: mpsc::Sender<Message>,
    mode: ClientMode,
    sessions: HashSet<String>,
    browser_contexts: HashSet<String>,
    discover_targets: bool,
    discover_filter: Option<Vec<TargetFilterEntry>>,
    known_targets: HashSet<String>,
    auto_attach: Option<AutoAttachConfig>,
    auto_attached_targets: HashSet<String>,
}

#[derive(Debug, Clone)]
struct SessionMeta {
    owner: ClientId,
    target_id: Option<String>,
    parent_session: Option<String>,
    focus_emulated: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum AttachKind {
    ExplicitClient,
    AutoAttach,
    PagePin,
}

#[derive(Debug)]
struct PendingAttach {
    upstream_id: u64,
    client_id: ClientId,
    target_id: Option<String>,
    kind: AttachKind,
    attached_event_forwarded: bool,
    rejected_by_filter: bool,
}

#[derive(Debug)]
struct PendingAutoAttachBatch {
    client_id: ClientId,
    orig_id: Value,
    remaining: usize,
}

#[derive(Debug)]
enum ClientReqExtra {
    None,
    AttachToTarget { target_id: String },
    AttachToBrowserTarget,
    DetachFromTarget { target_session_id: String },
    CreateBrowserContext,
    DisposeBrowserContext { browser_context_id: String },
    GetTargets { has_filter: bool },
}

#[derive(Debug)]
enum InternalOp {
    GetVersion {
        ready_tx: Option<oneshot::Sender<()>>,
    },
    SeedTargets {
        ready_tx: Option<oneshot::Sender<()>>,
    },
    HttpListTargets {
        reply_tx: oneshot::Sender<Result<Vec<Value>, String>>,
    },
    CheckTargetAllowed {
        target_id: String,
        reply_tx: oneshot::Sender<Result<bool, String>>,
    },
    ContinueClientAttach {
        client_id: ClientId,
        orig_id: Value,
        outer_session: Option<String>,
        params: Value,
        target_id: String,
    },
    CompleteSetDiscoverTargets {
        client_id: ClientId,
        orig_id: Value,
    },
    CompleteSetAutoAttach {
        client_id: ClientId,
        orig_id: Value,
    },
    AutoAttachOne {
        client_id: ClientId,
        target_id: String,
        batch_id: Option<u64>,
    },
    PagePinAttach {
        client_id: ClientId,
        target_id: String,
    },
    Ignore,
}

#[derive(Debug)]
enum PendingRequest {
    Client {
        client_id: ClientId,
        orig_id: Value,
        outer_session: Option<String>,
        extra: ClientReqExtra,
    },
    Internal(InternalOp),
}

enum HubMsg {
    RegisterBrowserClient {
        tx: mpsc::Sender<Message>,
        reply_tx: oneshot::Sender<ClientId>,
    },
    RegisterPageClient {
        target_id: String,
        tx: mpsc::Sender<Message>,
        reply_tx: oneshot::Sender<ClientId>,
    },
    ClientText {
        client_id: ClientId,
        text: String,
    },
    ClientDisconnected {
        client_id: ClientId,
    },
    HttpVersion {
        reply_tx: oneshot::Sender<BrowserVersion>,
    },
    HttpListTargets {
        reply_tx: oneshot::Sender<Result<Vec<Value>, String>>,
    },
    HttpStatus {
        reply_tx: oneshot::Sender<RelayStatus>,
    },
    CheckPageTargetAllowed {
        target_id: String,
        reply_tx: oneshot::Sender<Result<bool, String>>,
    },
}

struct RelayActor {
    listen_addr: SocketAddr,
    ws_url: String,
    no_focus: bool,
    emulate_focus: bool,
    token_required: bool,
    verbose: bool,
    started_at: Instant,
    url_filter: UrlFilter,

    upstream_tx: mpsc::Sender<Message>,
    next_upstream_id: u64,
    next_client_id: ClientId,
    next_batch_id: u64,

    browser_version: BrowserVersion,
    targets: HashMap<String, Value>,
    clients: HashMap<ClientId, ClientState>,
    session_owners: HashMap<String, SessionMeta>,
    pending_requests: HashMap<u64, PendingRequest>,
    pending_attaches: VecDeque<PendingAttach>,
    pending_auto_attach_batches: HashMap<u64, PendingAutoAttachBatch>,
}

impl RelayActor {
    #[allow(clippy::too_many_arguments)]
    fn new(
        listen_addr: SocketAddr,
        ws_url: String,
        no_focus: bool,
        emulate_focus: bool,
        token_required: bool,
        verbose: bool,
        url_filter: UrlFilter,
        upstream_tx: mpsc::Sender<Message>,
    ) -> Self {
        Self {
            listen_addr,
            ws_url,
            no_focus,
            emulate_focus,
            token_required,
            verbose,
            started_at: Instant::now(),
            url_filter,
            upstream_tx,
            next_upstream_id: 1,
            next_client_id: 1,
            next_batch_id: 1,
            browser_version: BrowserVersion::default(),
            targets: HashMap::new(),
            clients: HashMap::new(),
            session_owners: HashMap::new(),
            pending_requests: HashMap::new(),
            pending_attaches: VecDeque::new(),
            pending_auto_attach_batches: HashMap::new(),
        }
    }

    fn alloc_upstream_id(&mut self) -> u64 {
        let id = self.next_upstream_id;
        self.next_upstream_id = self.next_upstream_id.wrapping_add(1).max(1);
        id
    }

    fn send_upstream_json(&self, msg: &Value) -> bool {
        let text = msg.to_string();
        self.upstream_tx
            .try_send(Message::Text(text.into()))
            .is_ok()
    }

    fn send_internal(
        &mut self,
        method: &str,
        params: Value,
        session_id: Option<&str>,
        op: InternalOp,
    ) -> u64 {
        let id = self.alloc_upstream_id();
        let mut obj = Map::new();
        obj.insert("id".to_string(), json!(id));
        obj.insert("method".to_string(), json!(method));
        obj.insert("params".to_string(), params);
        if let Some(sid) = session_id {
            obj.insert("sessionId".to_string(), json!(sid));
        }
        self.pending_requests
            .insert(id, PendingRequest::Internal(op));
        let _ = self.send_upstream_json(&Value::Object(obj));
        id
    }

    fn send_to_client(&mut self, client_id: ClientId, msg: &Value) {
        let Some(client) = self.clients.get(&client_id) else {
            return;
        };
        let text = msg.to_string();
        if let Err(err) = client.tx.try_send(Message::Text(text.into())) {
            if self.verbose {
                eprintln!(
                    "chrome-cdp-relay: dropping client {client_id} due to outbound channel error: {err}"
                );
            }
            self.disconnect_client(client_id);
        }
    }

    fn send_client_result(
        &mut self,
        client_id: ClientId,
        orig_id: Value,
        outer_session: Option<&str>,
        result: Value,
    ) {
        let mut obj = Map::new();
        obj.insert("id".to_string(), orig_id);
        obj.insert("result".to_string(), result);
        if let Some(sid) = outer_session {
            if !self.is_pinned_session(client_id, sid) {
                obj.insert("sessionId".to_string(), json!(sid));
            }
        }
        self.send_to_client(client_id, &Value::Object(obj));
    }

    fn send_client_error(
        &mut self,
        client_id: ClientId,
        orig_id: Value,
        outer_session: Option<&str>,
        code: i64,
        message: &str,
    ) {
        let mut obj = Map::new();
        obj.insert("id".to_string(), orig_id);
        obj.insert(
            "error".to_string(),
            json!({ "code": code, "message": message }),
        );
        if let Some(sid) = outer_session {
            if !self.is_pinned_session(client_id, sid) {
                obj.insert("sessionId".to_string(), json!(sid));
            }
        }
        self.send_to_client(client_id, &Value::Object(obj));
    }

    fn is_pinned_session(&self, client_id: ClientId, session_id: &str) -> bool {
        self.clients.get(&client_id).is_some_and(|c| match &c.mode {
            ClientMode::Page {
                pinned_session: Some(p),
                ..
            } => p == session_id,
            _ => false,
        })
    }

    fn target_url(info: &Value) -> &str {
        info.get("url").and_then(Value::as_str).unwrap_or("")
    }

    fn target_id(info: &Value) -> Option<&str> {
        info.get("targetId").and_then(Value::as_str)
    }

    fn target_type(info: &Value) -> &str {
        info.get("type").and_then(Value::as_str).unwrap_or("")
    }

    fn is_target_info_allowed(&self, info: &Value) -> bool {
        self.url_filter.is_allowed(Self::target_url(info))
    }

    fn register_session(
        &mut self,
        session_id: String,
        owner: ClientId,
        target_id: Option<String>,
        parent_session: Option<String>,
    ) {
        if let Some(client) = self.clients.get_mut(&owner) {
            client.sessions.insert(session_id.clone());
            self.session_owners
                .entry(session_id)
                .or_insert(SessionMeta {
                    owner,
                    target_id,
                    parent_session,
                    focus_emulated: false,
                });
        }
    }

    fn remove_session_tree(&mut self, root_session_id: &str) {
        let mut queue = VecDeque::new();
        queue.push_back(root_session_id.to_string());
        while let Some(sid) = queue.pop_front() {
            if let Some(meta) = self.session_owners.remove(&sid) {
                if let Some(client) = self.clients.get_mut(&meta.owner) {
                    client.sessions.remove(&sid);
                    if let Some(tid) = meta.target_id.as_deref() {
                        client.auto_attached_targets.remove(tid);
                    }
                }
            }
            let children: Vec<String> = self
                .session_owners
                .iter()
                .filter_map(|(child_sid, meta)| {
                    if meta.parent_session.as_deref() == Some(sid.as_str()) {
                        Some(child_sid.clone())
                    } else {
                        None
                    }
                })
                .collect();
            for child in children {
                queue.push_back(child);
            }
        }
    }

    fn maybe_enable_focus_emulation(&mut self, session_id: &str, target_id: Option<&str>) {
        if !self.emulate_focus {
            return;
        }
        let Some(meta) = self.session_owners.get_mut(session_id) else {
            return;
        };
        if meta.focus_emulated {
            return;
        }
        let is_page_like = match target_id.and_then(|tid| self.targets.get(tid)) {
            Some(info) => Self::target_type(info) == "page",
            None => true,
        };
        if is_page_like {
            meta.focus_emulated = true;
            self.send_internal(
                "Emulation.setFocusEmulationEnabled",
                json!({ "enabled": true }),
                Some(session_id),
                InternalOp::Ignore,
            );
        }
    }

    fn trigger_startup_bootstrap(
        &mut self,
        version_ready: oneshot::Sender<()>,
        targets_ready: oneshot::Sender<()>,
    ) {
        self.send_internal(
            "Browser.getVersion",
            json!({}),
            None,
            InternalOp::GetVersion {
                ready_tx: Some(version_ready),
            },
        );
        self.send_internal(
            "Target.setDiscoverTargets",
            json!({ "discover": true }),
            None,
            InternalOp::Ignore,
        );
        self.send_internal(
            "Target.getTargets",
            json!({}),
            None,
            InternalOp::SeedTargets {
                ready_tx: Some(targets_ready),
            },
        );
    }

    fn handle_hub_msg(&mut self, msg: HubMsg) {
        match msg {
            HubMsg::RegisterBrowserClient { tx, reply_tx } => {
                let id = self.next_client_id;
                self.next_client_id += 1;
                self.clients.insert(
                    id,
                    ClientState {
                        tx,
                        mode: ClientMode::Browser,
                        sessions: HashSet::new(),
                        browser_contexts: HashSet::new(),
                        discover_targets: false,
                        discover_filter: None,
                        known_targets: HashSet::new(),
                        auto_attach: None,
                        auto_attached_targets: HashSet::new(),
                    },
                );
                let _ = reply_tx.send(id);
            }
            HubMsg::RegisterPageClient {
                target_id,
                tx,
                reply_tx,
            } => {
                let id = self.next_client_id;
                self.next_client_id += 1;
                self.clients.insert(
                    id,
                    ClientState {
                        tx,
                        mode: ClientMode::Page {
                            pinned_session: None,
                            buffered_msgs: Vec::new(),
                        },
                        sessions: HashSet::new(),
                        browser_contexts: HashSet::new(),
                        discover_targets: false,
                        discover_filter: None,
                        known_targets: HashSet::new(),
                        auto_attach: None,
                        auto_attached_targets: HashSet::new(),
                    },
                );
                let upstream_id = self.send_internal(
                    "Target.attachToTarget",
                    json!({ "targetId": target_id, "flatten": true }),
                    None,
                    InternalOp::PagePinAttach {
                        client_id: id,
                        target_id: target_id.clone(),
                    },
                );
                self.pending_attaches.push_back(PendingAttach {
                    upstream_id,
                    client_id: id,
                    target_id: Some(target_id),
                    kind: AttachKind::PagePin,
                    attached_event_forwarded: false,
                    rejected_by_filter: false,
                });
                let _ = reply_tx.send(id);
            }
            HubMsg::ClientText { client_id, text } => {
                self.handle_client_text(client_id, text);
            }
            HubMsg::ClientDisconnected { client_id } => {
                self.disconnect_client(client_id);
            }
            HubMsg::HttpVersion { reply_tx } => {
                let _ = reply_tx.send(self.browser_version.clone());
            }
            HubMsg::HttpListTargets { reply_tx } => {
                self.send_internal(
                    "Target.getTargets",
                    json!({}),
                    None,
                    InternalOp::HttpListTargets { reply_tx },
                );
            }
            HubMsg::HttpStatus { reply_tx } => {
                let browser_contexts = self
                    .clients
                    .values()
                    .map(|c| c.browser_contexts.len())
                    .sum();
                let status = RelayStatus {
                    pid: std::process::id(),
                    listen_addr: self.listen_addr.to_string(),
                    ws_url: self.ws_url.clone(),
                    upstream_connected: true,
                    clients: self.clients.len(),
                    sessions: self.session_owners.len(),
                    browser_contexts,
                    no_focus: self.no_focus,
                    emulate_focus: self.emulate_focus,
                    token_required: self.token_required,
                    uptime_seconds: self.started_at.elapsed().as_secs(),
                };
                let _ = reply_tx.send(status);
            }
            HubMsg::CheckPageTargetAllowed {
                target_id,
                reply_tx,
            } => {
                if !self.url_filter.is_active() {
                    let _ = reply_tx.send(Ok(true));
                    return;
                }
                if let Some(info) = self.targets.get(&target_id) {
                    let _ = reply_tx.send(Ok(self.is_target_info_allowed(info)));
                    return;
                }
                self.send_internal(
                    "Target.getTargets",
                    json!({}),
                    None,
                    InternalOp::CheckTargetAllowed {
                        target_id,
                        reply_tx,
                    },
                );
            }
        }
    }

    fn disconnect_client(&mut self, client_id: ClientId) {
        let Some(client) = self.clients.remove(&client_id) else {
            return;
        };

        // Remove any pending auto-attach batches belonging to this client.
        self.pending_auto_attach_batches
            .retain(|_, b| b.client_id != client_id);

        // Detach every session owned by this client.
        let sessions: Vec<String> = client.sessions.into_iter().collect();
        for sid in &sessions {
            self.session_owners.remove(sid);
        }
        for sid in sessions {
            self.send_internal(
                "Target.detachFromTarget",
                json!({ "sessionId": sid }),
                None,
                InternalOp::Ignore,
            );
        }

        // Dispose every browser context created by this client.
        for ctx_id in client.browser_contexts {
            self.send_internal(
                "Target.disposeBrowserContext",
                json!({ "browserContextId": ctx_id }),
                None,
                InternalOp::Ignore,
            );
        }
    }

    fn handle_client_text(&mut self, client_id: ClientId, text: String) {
        // For page-pinned clients still awaiting initial attach, buffer commands.
        if let Some(client) = self.clients.get_mut(&client_id) {
            if let ClientMode::Page {
                pinned_session: None,
                buffered_msgs,
            } = &mut client.mode
            {
                buffered_msgs.push(text);
                return;
            }
        } else {
            return;
        }

        let parsed: Value = match serde_json::from_str(&text) {
            Ok(v) => v,
            Err(err) => {
                if self.verbose {
                    eprintln!(
                        "chrome-cdp-relay: ignoring invalid JSON from client {client_id}: {err}"
                    );
                }
                return;
            }
        };

        let Some(obj) = parsed.as_object() else {
            return;
        };
        let Some(orig_id) = obj.get("id").cloned() else {
            return;
        };
        let Some(method) = obj
            .get("method")
            .and_then(Value::as_str)
            .map(str::to_string)
        else {
            self.send_client_error(client_id, orig_id, None, -32600, "Missing method");
            return;
        };

        let mut outer_session = obj
            .get("sessionId")
            .and_then(Value::as_str)
            .map(str::to_string);

        // For page-pinned connections, inject the pinned sessionId when absent.
        if outer_session.is_none() {
            if let Some(ClientState {
                mode:
                    ClientMode::Page {
                        pinned_session: Some(pinned),
                        ..
                    },
                ..
            }) = self.clients.get(&client_id)
            {
                outer_session = Some(pinned.clone());
            }
        }

        // Enforce strict sessionId isolation on every session-scoped command.
        if let Some(ref sid) = outer_session {
            let owned = self
                .session_owners
                .get(sid)
                .is_some_and(|meta| meta.owner == client_id);
            if !owned {
                self.send_client_error(
                    client_id,
                    orig_id,
                    Some(sid),
                    -32001,
                    "Session with given id not found",
                );
                return;
            }
        }

        let mut params = obj.get("params").cloned().unwrap_or_else(|| json!({}));

        // 1. Block Browser.close unconditionally so closing a client never quits the browser.
        if method == "Browser.close" {
            if self.verbose {
                eprintln!("chrome-cdp-relay: suppressed Browser.close from client {client_id}");
            }
            self.send_client_result(client_id, orig_id, outer_session.as_deref(), json!({}));
            return;
        }

        // 2. Enforce --no-focus policies.
        if self.no_focus {
            if method == "Target.activateTarget" || method == "Page.bringToFront" {
                self.send_client_result(client_id, orig_id, outer_session.as_deref(), json!({}));
                return;
            }
            if method == "Target.createTarget" {
                let is_new_window = params
                    .get("newWindow")
                    .and_then(Value::as_bool)
                    .unwrap_or(false);
                if !is_new_window {
                    if !params.is_object() {
                        params = json!({});
                    }
                    if let Some(map) = params.as_object_mut() {
                        map.insert("background".to_string(), json!(true));
                    }
                }
            }
        }

        // 3. Multiplex browser-level Target.setDiscoverTargets per client.
        if method == "Target.setDiscoverTargets" && outer_session.is_none() {
            let discover = params
                .get("discover")
                .and_then(Value::as_bool)
                .unwrap_or(false);
            let filter = parse_target_filter(Some(&params));
            if let Some(client) = self.clients.get_mut(&client_id) {
                client.discover_targets = discover;
                client.discover_filter = if discover { filter } else { None };
                if !discover {
                    client.known_targets.clear();
                }
            }
            if discover {
                self.send_internal(
                    "Target.getTargets",
                    json!({}),
                    None,
                    InternalOp::CompleteSetDiscoverTargets { client_id, orig_id },
                );
            } else {
                self.send_client_result(client_id, orig_id, None, json!({}));
            }
            return;
        }

        // 4. Multiplex browser-level Target.setAutoAttach per client so clients never
        // clobber each other's auto-attach state or stall user tabs with waitForDebuggerOnStart.
        if method == "Target.setAutoAttach" && outer_session.is_none() {
            let auto_attach = params
                .get("autoAttach")
                .and_then(Value::as_bool)
                .unwrap_or(false);
            let flatten = params
                .get("flatten")
                .and_then(Value::as_bool)
                .unwrap_or(false);
            let filter = parse_target_filter(Some(&params));
            if let Some(client) = self.clients.get_mut(&client_id) {
                if auto_attach {
                    client.auto_attach = Some(AutoAttachConfig { flatten, filter });
                } else {
                    client.auto_attach = None;
                }
            }
            if auto_attach {
                self.send_internal(
                    "Target.getTargets",
                    json!({}),
                    None,
                    InternalOp::CompleteSetAutoAttach { client_id, orig_id },
                );
            } else {
                self.send_client_result(client_id, orig_id, None, json!({}));
            }
            return;
        }

        // 5. Enforce session ownership on Target.detachFromTarget & Target.sendMessageToTarget.
        if method == "Target.sendMessageToTarget" {
            if let Some(sid) = params.get("sessionId").and_then(Value::as_str) {
                let owned = self
                    .session_owners
                    .get(sid)
                    .is_some_and(|meta| meta.owner == client_id);
                if !owned {
                    self.send_client_error(
                        client_id,
                        orig_id,
                        outer_session.as_deref(),
                        -32001,
                        "Session with given id not found",
                    );
                    return;
                }
            }
        }

        if method == "Target.detachFromTarget" {
            let target_sid = params
                .get("sessionId")
                .and_then(Value::as_str)
                .map(str::to_string)
                .or_else(|| outer_session.clone());
            if let Some(ref sid) = target_sid {
                let owned = self
                    .session_owners
                    .get(sid)
                    .is_some_and(|meta| meta.owner == client_id);
                if !owned {
                    self.send_client_error(
                        client_id,
                        orig_id,
                        outer_session.as_deref(),
                        -32001,
                        "Session with given id not found",
                    );
                    return;
                }
                self.forward_client_request(
                    client_id,
                    orig_id,
                    &method,
                    params,
                    outer_session,
                    ClientReqExtra::DetachFromTarget {
                        target_session_id: sid.clone(),
                    },
                );
                return;
            }
        }

        // 6. Enforce browser context isolation on Target.disposeBrowserContext.
        if method == "Target.disposeBrowserContext" {
            if let Some(ctx_id) = params
                .get("browserContextId")
                .and_then(Value::as_str)
                .map(str::to_string)
            {
                let owned_by_other = self
                    .clients
                    .iter()
                    .any(|(&cid, c)| cid != client_id && c.browser_contexts.contains(&ctx_id));
                if owned_by_other {
                    self.send_client_error(
                        client_id,
                        orig_id,
                        outer_session.as_deref(),
                        -32000,
                        "Browser context belongs to another client",
                    );
                    return;
                }
                self.forward_client_request(
                    client_id,
                    orig_id,
                    &method,
                    params,
                    outer_session,
                    ClientReqExtra::DisposeBrowserContext {
                        browser_context_id: ctx_id,
                    },
                );
                return;
            }
        }

        // 7. Enforce URL filtering on Target.attachToTarget before touching upstream.
        if method == "Target.attachToTarget" {
            let Some(target_id) = params
                .get("targetId")
                .and_then(Value::as_str)
                .map(str::to_string)
            else {
                self.send_client_error(
                    client_id,
                    orig_id,
                    outer_session.as_deref(),
                    -32602,
                    "Missing targetId parameter",
                );
                return;
            };

            if self.url_filter.is_active() {
                if let Some(info) = self.targets.get(&target_id) {
                    if !self.is_target_info_allowed(info) {
                        self.send_client_error(
                            client_id,
                            orig_id,
                            outer_session.as_deref(),
                            -32000,
                            "Target is excluded by URL filter",
                        );
                        return;
                    }
                } else {
                    // Refresh target list before attaching to an uncached target while URL filters are active.
                    self.send_internal(
                        "Target.getTargets",
                        json!({}),
                        None,
                        InternalOp::ContinueClientAttach {
                            client_id,
                            orig_id,
                            outer_session,
                            params,
                            target_id,
                        },
                    );
                    return;
                }
            }

            self.forward_client_attach(client_id, orig_id, outer_session, params, target_id);
            return;
        }

        // 8. Track special methods that mutate client-owned state or need response filtering.
        let extra = match method.as_str() {
            "Target.attachToBrowserTarget" => {
                let upstream_id = self.forward_client_request(
                    client_id,
                    orig_id,
                    &method,
                    params,
                    outer_session,
                    ClientReqExtra::AttachToBrowserTarget,
                );
                self.pending_attaches.push_back(PendingAttach {
                    upstream_id,
                    client_id,
                    target_id: None,
                    kind: AttachKind::ExplicitClient,
                    attached_event_forwarded: false,
                    rejected_by_filter: false,
                });
                return;
            }
            "Target.createBrowserContext" => ClientReqExtra::CreateBrowserContext,
            "Target.getTargets" => ClientReqExtra::GetTargets {
                has_filter: params.get("filter").is_some(),
            },
            _ => ClientReqExtra::None,
        };

        self.forward_client_request(client_id, orig_id, &method, params, outer_session, extra);
    }

    fn forward_client_attach(
        &mut self,
        client_id: ClientId,
        orig_id: Value,
        outer_session: Option<String>,
        params: Value,
        target_id: String,
    ) {
        let upstream_id = self.forward_client_request(
            client_id,
            orig_id,
            "Target.attachToTarget",
            params,
            outer_session,
            ClientReqExtra::AttachToTarget {
                target_id: target_id.clone(),
            },
        );
        self.pending_attaches.push_back(PendingAttach {
            upstream_id,
            client_id,
            target_id: Some(target_id),
            kind: AttachKind::ExplicitClient,
            attached_event_forwarded: false,
            rejected_by_filter: false,
        });
    }

    fn forward_client_request(
        &mut self,
        client_id: ClientId,
        orig_id: Value,
        method: &str,
        params: Value,
        outer_session: Option<String>,
        extra: ClientReqExtra,
    ) -> u64 {
        let upstream_id = self.alloc_upstream_id();
        let mut obj = Map::new();
        obj.insert("id".to_string(), json!(upstream_id));
        obj.insert("method".to_string(), json!(method));
        obj.insert("params".to_string(), params);
        if let Some(ref sid) = outer_session {
            obj.insert("sessionId".to_string(), json!(sid));
        }
        self.pending_requests.insert(
            upstream_id,
            PendingRequest::Client {
                client_id,
                orig_id,
                outer_session,
                extra,
            },
        );
        let _ = self.send_upstream_json(&Value::Object(obj));
        upstream_id
    }

    fn handle_upstream_text(&mut self, text: &str) {
        let parsed: Value = match serde_json::from_str(text) {
            Ok(v) => v,
            Err(err) => {
                if self.verbose {
                    eprintln!("chrome-cdp-relay: ignoring non-JSON upstream frame: {err}");
                }
                return;
            }
        };
        let Some(obj) = parsed.as_object() else {
            return;
        };

        if let Some(id_val) = obj.get("id").and_then(Value::as_u64) {
            self.handle_upstream_response(id_val, obj);
        } else if let Some(method) = obj.get("method").and_then(Value::as_str) {
            self.handle_upstream_event(method, obj);
        }
    }

    fn handle_upstream_response(&mut self, upstream_id: u64, obj: &Map<String, Value>) {
        let Some(pending) = self.pending_requests.remove(&upstream_id) else {
            return;
        };

        match pending {
            PendingRequest::Internal(op) => {
                self.handle_internal_response(upstream_id, op, obj);
            }
            PendingRequest::Client {
                client_id,
                orig_id,
                outer_session,
                extra,
            } => {
                self.handle_client_response(
                    upstream_id,
                    client_id,
                    orig_id,
                    outer_session,
                    extra,
                    obj,
                );
            }
        }
    }

    fn update_targets_cache(&mut self, target_infos: &[Value], replace_all: bool) {
        if replace_all {
            self.targets.clear();
        }
        for info in target_infos {
            if let Some(tid) = Self::target_id(info) {
                self.targets.insert(tid.to_string(), info.clone());
            }
        }
    }

    fn handle_internal_response(
        &mut self,
        upstream_id: u64,
        op: InternalOp,
        obj: &Map<String, Value>,
    ) {
        let result = obj.get("result");
        let error = obj.get("error");

        match op {
            InternalOp::GetVersion { ready_tx } => {
                if let Some(res) = result {
                    self.browser_version = BrowserVersion {
                        product: res
                            .get("product")
                            .and_then(Value::as_str)
                            .unwrap_or("Chrome/cdp-relay")
                            .to_string(),
                        protocol_version: res
                            .get("protocolVersion")
                            .and_then(Value::as_str)
                            .unwrap_or("1.3")
                            .to_string(),
                        user_agent: res
                            .get("userAgent")
                            .and_then(Value::as_str)
                            .unwrap_or("Mozilla/5.0")
                            .to_string(),
                        js_version: res
                            .get("jsVersion")
                            .and_then(Value::as_str)
                            .unwrap_or("")
                            .to_string(),
                        revision: res
                            .get("revision")
                            .and_then(Value::as_str)
                            .unwrap_or("")
                            .to_string(),
                    };
                }
                if let Some(tx) = ready_tx {
                    let _ = tx.send(());
                }
            }
            InternalOp::SeedTargets { ready_tx } => {
                if let Some(infos) = result
                    .and_then(|r| r.get("targetInfos"))
                    .and_then(Value::as_array)
                {
                    self.update_targets_cache(infos, true);
                }
                if let Some(tx) = ready_tx {
                    let _ = tx.send(());
                }
            }
            InternalOp::HttpListTargets { reply_tx } => {
                if let Some(err) = error {
                    let _ = reply_tx.send(Err(err.to_string()));
                    return;
                }
                let infos = result
                    .and_then(|r| r.get("targetInfos"))
                    .and_then(Value::as_array)
                    .cloned()
                    .unwrap_or_default();
                self.update_targets_cache(&infos, true);
                let filtered: Vec<Value> = infos
                    .into_iter()
                    .filter(|info| self.is_target_info_allowed(info))
                    .collect();
                let _ = reply_tx.send(Ok(filtered));
            }
            InternalOp::CheckTargetAllowed {
                target_id,
                reply_tx,
            } => {
                if let Some(infos) = result
                    .and_then(|r| r.get("targetInfos"))
                    .and_then(Value::as_array)
                {
                    self.update_targets_cache(infos, true);
                }
                let allowed = match self.targets.get(&target_id) {
                    Some(info) => self.is_target_info_allowed(info),
                    None => true,
                };
                let _ = reply_tx.send(Ok(allowed));
            }
            InternalOp::ContinueClientAttach {
                client_id,
                orig_id,
                outer_session,
                params,
                target_id,
            } => {
                if !self.clients.contains_key(&client_id) {
                    return;
                }
                if let Some(infos) = result
                    .and_then(|r| r.get("targetInfos"))
                    .and_then(Value::as_array)
                {
                    self.update_targets_cache(infos, true);
                }
                if let Some(info) = self.targets.get(&target_id) {
                    if !self.is_target_info_allowed(info) {
                        self.send_client_error(
                            client_id,
                            orig_id,
                            outer_session.as_deref(),
                            -32000,
                            "Target is excluded by URL filter",
                        );
                        return;
                    }
                }
                self.forward_client_attach(client_id, orig_id, outer_session, params, target_id);
            }
            InternalOp::CompleteSetDiscoverTargets { client_id, orig_id } => {
                if let Some(infos) = result
                    .and_then(|r| r.get("targetInfos"))
                    .and_then(Value::as_array)
                {
                    self.update_targets_cache(infos, true);
                }
                let to_emit: Vec<Value> = if let Some(client) = self.clients.get_mut(&client_id) {
                    if !client.discover_targets {
                        Vec::new()
                    } else {
                        let mut out = Vec::new();
                        for (tid, info) in &self.targets {
                            if !self.url_filter.is_allowed(Self::target_url(info)) {
                                continue;
                            }
                            if !matches_target_filter(
                                client.discover_filter.as_deref(),
                                Self::target_type(info),
                                false,
                            ) {
                                continue;
                            }
                            if client.known_targets.insert(tid.clone()) {
                                out.push(info.clone());
                            }
                        }
                        out
                    }
                } else {
                    return;
                };
                for info in to_emit {
                    self.send_to_client(
                        client_id,
                        &json!({
                            "method": "Target.targetCreated",
                            "params": { "targetInfo": info }
                        }),
                    );
                }
                self.send_client_result(client_id, orig_id, None, json!({}));
            }
            InternalOp::CompleteSetAutoAttach { client_id, orig_id } => {
                if let Some(infos) = result
                    .and_then(|r| r.get("targetInfos"))
                    .and_then(Value::as_array)
                {
                    self.update_targets_cache(infos, true);
                }
                let attach_list: Vec<(String, bool)> =
                    if let Some(client) = self.clients.get_mut(&client_id) {
                        if let Some(cfg) = client.auto_attach.clone() {
                            let mut list = Vec::new();
                            for (tid, info) in &self.targets {
                                if !self.url_filter.is_allowed(Self::target_url(info)) {
                                    continue;
                                }
                                if !matches_target_filter(
                                    cfg.filter.as_deref(),
                                    Self::target_type(info),
                                    true,
                                ) {
                                    continue;
                                }
                                if client.auto_attached_targets.insert(tid.clone()) {
                                    list.push((tid.clone(), cfg.flatten));
                                }
                            }
                            list
                        } else {
                            Vec::new()
                        }
                    } else {
                        return;
                    };

                if attach_list.is_empty() {
                    self.send_client_result(client_id, orig_id, None, json!({}));
                    return;
                }

                let batch_id = self.next_batch_id;
                self.next_batch_id += 1;
                self.pending_auto_attach_batches.insert(
                    batch_id,
                    PendingAutoAttachBatch {
                        client_id,
                        orig_id,
                        remaining: attach_list.len(),
                    },
                );

                for (tid, flatten) in attach_list {
                    let uid = self.send_internal(
                        "Target.attachToTarget",
                        json!({ "targetId": tid, "flatten": flatten }),
                        None,
                        InternalOp::AutoAttachOne {
                            client_id,
                            target_id: tid.clone(),
                            batch_id: Some(batch_id),
                        },
                    );
                    self.pending_attaches.push_back(PendingAttach {
                        upstream_id: uid,
                        client_id,
                        target_id: Some(tid),
                        kind: AttachKind::AutoAttach,
                        attached_event_forwarded: false,
                        rejected_by_filter: false,
                    });
                }
            }
            InternalOp::AutoAttachOne {
                client_id,
                target_id,
                batch_id,
            } => {
                let pa = self.take_pending_attach(upstream_id);
                if let Some(sid) = result
                    .and_then(|r| r.get("sessionId"))
                    .and_then(Value::as_str)
                    .map(str::to_string)
                {
                    let rejected = pa.as_ref().is_some_and(|p| p.rejected_by_filter);
                    let already_emitted = pa.as_ref().is_some_and(|p| p.attached_event_forwarded);
                    if rejected || !self.clients.contains_key(&client_id) {
                        if !rejected {
                            self.send_internal(
                                "Target.detachFromTarget",
                                json!({ "sessionId": sid }),
                                None,
                                InternalOp::Ignore,
                            );
                        }
                    } else {
                        self.register_session(
                            sid.clone(),
                            client_id,
                            Some(target_id.clone()),
                            None,
                        );
                        self.maybe_enable_focus_emulation(&sid, Some(&target_id));
                        if !already_emitted {
                            let target_info = self.targets.get(&target_id).cloned().unwrap_or_else(
                                || json!({ "targetId": target_id, "type": "page", "title": "", "url": "" }),
                            );
                            self.send_to_client(
                                client_id,
                                &json!({
                                    "method": "Target.attachedToTarget",
                                    "params": {
                                        "sessionId": sid,
                                        "targetInfo": target_info,
                                        "waitingForDebugger": false
                                    }
                                }),
                            );
                        }
                    }
                } else if let Some(client) = self.clients.get_mut(&client_id) {
                    client.auto_attached_targets.remove(&target_id);
                }

                if let Some(bid) = batch_id {
                    self.finish_auto_attach_batch_item(bid);
                }
            }
            InternalOp::PagePinAttach {
                client_id,
                target_id,
            } => {
                let pa = self.take_pending_attach(upstream_id);
                let rejected = pa.as_ref().is_some_and(|p| p.rejected_by_filter);
                let sid_opt = result
                    .and_then(|r| r.get("sessionId"))
                    .and_then(Value::as_str)
                    .map(str::to_string);

                match sid_opt {
                    Some(sid) if !rejected && self.clients.contains_key(&client_id) => {
                        self.register_session(
                            sid.clone(),
                            client_id,
                            Some(target_id.clone()),
                            None,
                        );
                        self.maybe_enable_focus_emulation(&sid, Some(&target_id));
                        let buffered = if let Some(client) = self.clients.get_mut(&client_id) {
                            if let ClientMode::Page {
                                pinned_session,
                                buffered_msgs,
                            } = &mut client.mode
                            {
                                *pinned_session = Some(sid);
                                std::mem::take(buffered_msgs)
                            } else {
                                Vec::new()
                            }
                        } else {
                            Vec::new()
                        };
                        for text in buffered {
                            self.handle_client_text(client_id, text);
                        }
                    }
                    Some(sid) => {
                        if !rejected {
                            self.send_internal(
                                "Target.detachFromTarget",
                                json!({ "sessionId": sid }),
                                None,
                                InternalOp::Ignore,
                            );
                        }
                        self.disconnect_client(client_id);
                    }
                    None => {
                        self.disconnect_client(client_id);
                    }
                }
            }
            InternalOp::Ignore => {}
        }
    }

    fn finish_auto_attach_batch_item(&mut self, batch_id: u64) {
        let done = if let Some(batch) = self.pending_auto_attach_batches.get_mut(&batch_id) {
            batch.remaining = batch.remaining.saturating_sub(1);
            batch.remaining == 0
        } else {
            false
        };
        if done {
            if let Some(batch) = self.pending_auto_attach_batches.remove(&batch_id) {
                self.send_client_result(batch.client_id, batch.orig_id, None, json!({}));
            }
        }
    }

    fn take_pending_attach(&mut self, upstream_id: u64) -> Option<PendingAttach> {
        let idx = self
            .pending_attaches
            .iter()
            .position(|p| p.upstream_id == upstream_id)?;
        self.pending_attaches.remove(idx)
    }

    fn handle_client_response(
        &mut self,
        upstream_id: u64,
        client_id: ClientId,
        orig_id: Value,
        outer_session: Option<String>,
        extra: ClientReqExtra,
        obj: &Map<String, Value>,
    ) {
        let client_alive = self.clients.contains_key(&client_id);
        let pending_attach = match &extra {
            ClientReqExtra::AttachToTarget { .. } | ClientReqExtra::AttachToBrowserTarget => {
                self.take_pending_attach(upstream_id)
            }
            _ => None,
        };

        // If the client disconnected while an attach or browser context creation was in flight,
        // clean up the newly created upstream resource immediately so nothing leaks.
        if !client_alive {
            if let Some(res) = obj.get("result") {
                match extra {
                    ClientReqExtra::AttachToTarget { .. }
                    | ClientReqExtra::AttachToBrowserTarget => {
                        if let Some(sid) = res.get("sessionId").and_then(Value::as_str) {
                            let already_detached = pending_attach
                                .as_ref()
                                .is_some_and(|p| p.rejected_by_filter);
                            if !already_detached {
                                self.send_internal(
                                    "Target.detachFromTarget",
                                    json!({ "sessionId": sid }),
                                    None,
                                    InternalOp::Ignore,
                                );
                            }
                        }
                    }
                    ClientReqExtra::CreateBrowserContext => {
                        if let Some(ctx_id) = res.get("browserContextId").and_then(Value::as_str) {
                            self.send_internal(
                                "Target.disposeBrowserContext",
                                json!({ "browserContextId": ctx_id }),
                                None,
                                InternalOp::Ignore,
                            );
                        }
                    }
                    _ => {}
                }
            }
            return;
        }

        if pending_attach
            .as_ref()
            .is_some_and(|p| p.rejected_by_filter)
        {
            self.send_client_error(
                client_id,
                orig_id,
                outer_session.as_deref(),
                -32000,
                "Target is excluded by URL filter",
            );
            return;
        }

        let mut resp_obj = obj.clone();
        resp_obj.insert("id".to_string(), orig_id);

        // Strip pinned page sessionId so page-level WS clients see clean page responses.
        if let Some(sid) = resp_obj
            .get("sessionId")
            .and_then(Value::as_str)
            .map(str::to_string)
        {
            if self.is_pinned_session(client_id, &sid) {
                resp_obj.remove("sessionId");
            }
        }

        if let Some(res) = resp_obj.get_mut("result") {
            match extra {
                ClientReqExtra::AttachToTarget { target_id } => {
                    if let Some(sid) = res
                        .get("sessionId")
                        .and_then(Value::as_str)
                        .map(str::to_string)
                    {
                        self.register_session(
                            sid.clone(),
                            client_id,
                            Some(target_id.clone()),
                            outer_session.clone(),
                        );
                        self.maybe_enable_focus_emulation(&sid, Some(&target_id));
                    }
                }
                ClientReqExtra::AttachToBrowserTarget => {
                    if let Some(sid) = res
                        .get("sessionId")
                        .and_then(Value::as_str)
                        .map(str::to_string)
                    {
                        self.register_session(sid, client_id, None, outer_session.clone());
                    }
                }
                ClientReqExtra::DetachFromTarget { target_session_id } => {
                    self.remove_session_tree(&target_session_id);
                }
                ClientReqExtra::CreateBrowserContext => {
                    if let Some(ctx_id) = res
                        .get("browserContextId")
                        .and_then(Value::as_str)
                        .map(str::to_string)
                    {
                        if let Some(client) = self.clients.get_mut(&client_id) {
                            client.browser_contexts.insert(ctx_id);
                        }
                    }
                }
                ClientReqExtra::DisposeBrowserContext { browser_context_id } => {
                    if let Some(client) = self.clients.get_mut(&client_id) {
                        client.browser_contexts.remove(&browser_context_id);
                    }
                }
                ClientReqExtra::GetTargets { has_filter } => {
                    if let Some(infos) = res.get_mut("targetInfos").and_then(Value::as_array_mut) {
                        self.update_targets_cache(infos, !has_filter);
                        if self.url_filter.is_active() {
                            infos.retain(|info| self.url_filter.is_allowed(Self::target_url(info)));
                        }
                    }
                }
                ClientReqExtra::None => {}
            }
        }

        self.send_to_client(client_id, &Value::Object(resp_obj));
    }

    fn handle_upstream_event(&mut self, method: &str, obj: &Map<String, Value>) {
        let outer_session = obj
            .get("sessionId")
            .and_then(Value::as_str)
            .map(str::to_string);

        // 1. Session-scoped events: route strictly to the owning client.
        if let Some(ref sid) = outer_session {
            let Some(owner) = self.session_owners.get(sid).map(|m| m.owner) else {
                return;
            };

            // Track nested child auto-attach / attach events inside an owned session.
            if method == "Target.attachedToTarget" {
                if let Some(params) = obj.get("params") {
                    let child_sid = params
                        .get("sessionId")
                        .and_then(Value::as_str)
                        .map(str::to_string);
                    let target_info = params.get("targetInfo");
                    let target_id = target_info.and_then(Self::target_id).map(str::to_string);

                    if let Some(info) = target_info {
                        if let Some(tid) = Self::target_id(info) {
                            self.targets.insert(tid.to_string(), info.clone());
                        }
                        if !self.is_target_info_allowed(info) {
                            if let Some(csid) = child_sid {
                                self.send_internal(
                                    "Target.detachFromTarget",
                                    json!({ "sessionId": csid }),
                                    None,
                                    InternalOp::Ignore,
                                );
                            }
                            if let Some(tid) = target_id.as_deref() {
                                if let Some(pa) = self.pending_attaches.iter_mut().find(|p| {
                                    p.client_id == owner
                                        && p.target_id.as_deref() == Some(tid)
                                        && !p.attached_event_forwarded
                                }) {
                                    pa.rejected_by_filter = true;
                                }
                            }
                            return;
                        }
                    }

                    if let Some(csid) = child_sid {
                        self.register_session(
                            csid.clone(),
                            owner,
                            target_id.clone(),
                            Some(sid.clone()),
                        );
                        self.maybe_enable_focus_emulation(&csid, target_id.as_deref());
                    }
                    if let Some(tid) = target_id.as_deref() {
                        if let Some(pa) = self.pending_attaches.iter_mut().find(|p| {
                            p.client_id == owner
                                && p.target_id.as_deref() == Some(tid)
                                && !p.attached_event_forwarded
                        }) {
                            pa.attached_event_forwarded = true;
                        }
                    }
                }
            } else if method == "Target.detachedFromTarget" {
                if let Some(detached_sid) = obj
                    .get("params")
                    .and_then(|p| p.get("sessionId"))
                    .and_then(Value::as_str)
                    .map(str::to_string)
                {
                    self.remove_session_tree(&detached_sid);
                }
            }

            let mut out_obj = obj.clone();
            if self.is_pinned_session(owner, sid) {
                out_obj.remove("sessionId");
            }
            self.send_to_client(owner, &Value::Object(out_obj));
            return;
        }

        // 2. Browser-level events (no outer sessionId).
        match method {
            "Target.targetCreated" | "Target.targetInfoChanged" => {
                let Some(info) = obj.get("params").and_then(|p| p.get("targetInfo")).cloned()
                else {
                    return;
                };
                let Some(tid) = Self::target_id(&info).map(str::to_string) else {
                    return;
                };
                self.targets.insert(tid.clone(), info.clone());
                self.dispatch_target_update(&tid, &info);
            }
            "Target.targetDestroyed" => {
                let Some(tid) = obj
                    .get("params")
                    .and_then(|p| p.get("targetId"))
                    .and_then(Value::as_str)
                    .map(str::to_string)
                else {
                    return;
                };
                self.targets.remove(&tid);
                let recipients: Vec<ClientId> = self
                    .clients
                    .iter_mut()
                    .filter_map(|(&cid, client)| {
                        client.auto_attached_targets.remove(&tid);
                        if client.discover_targets && client.known_targets.remove(&tid) {
                            Some(cid)
                        } else {
                            None
                        }
                    })
                    .collect();
                let ev = Value::Object(obj.clone());
                for cid in recipients {
                    self.send_to_client(cid, &ev);
                }
            }
            "Target.attachedToTarget" => {
                let Some(params) = obj.get("params") else {
                    return;
                };
                let Some(sid) = params
                    .get("sessionId")
                    .and_then(Value::as_str)
                    .map(str::to_string)
                else {
                    return;
                };
                let target_info = params.get("targetInfo");
                let target_id = target_info.and_then(Self::target_id).map(str::to_string);
                if let Some(info) = target_info {
                    if let Some(tid) = Self::target_id(info) {
                        self.targets.insert(tid.to_string(), info.clone());
                    }
                }

                // Match against FIFO pending attach for this targetId (or any browser attach).
                let pa_idx = self.pending_attaches.iter().position(|p| {
                    !p.attached_event_forwarded
                        && !p.rejected_by_filter
                        && (p.target_id.is_none() || p.target_id == target_id)
                });
                let Some(idx) = pa_idx else {
                    return;
                };

                let allowed = target_info.is_none_or(|info| self.is_target_info_allowed(info));
                if !allowed {
                    self.pending_attaches[idx].rejected_by_filter = true;
                    self.send_internal(
                        "Target.detachFromTarget",
                        json!({ "sessionId": sid }),
                        None,
                        InternalOp::Ignore,
                    );
                    return;
                }

                let client_id = self.pending_attaches[idx].client_id;
                let kind = self.pending_attaches[idx].kind;
                self.pending_attaches[idx].attached_event_forwarded = true;

                if !self.clients.contains_key(&client_id) {
                    self.send_internal(
                        "Target.detachFromTarget",
                        json!({ "sessionId": sid }),
                        None,
                        InternalOp::Ignore,
                    );
                    return;
                }

                self.register_session(sid, client_id, target_id, None);
                if kind != AttachKind::PagePin {
                    self.send_to_client(client_id, &Value::Object(obj.clone()));
                }
            }
            "Target.detachedFromTarget" => {
                let Some(sid) = obj
                    .get("params")
                    .and_then(|p| p.get("sessionId"))
                    .and_then(Value::as_str)
                    .map(str::to_string)
                else {
                    return;
                };
                let Some(owner) = self.session_owners.get(&sid).map(|m| m.owner) else {
                    return;
                };
                let is_pinned = self.is_pinned_session(owner, &sid);
                self.remove_session_tree(&sid);
                if !is_pinned {
                    self.send_to_client(owner, &Value::Object(obj.clone()));
                }
            }
            "Target.receivedMessageFromTarget" => {
                let Some(sid) = obj
                    .get("params")
                    .and_then(|p| p.get("sessionId"))
                    .and_then(Value::as_str)
                else {
                    return;
                };
                if let Some(owner) = self.session_owners.get(sid).map(|m| m.owner) {
                    self.send_to_client(owner, &Value::Object(obj.clone()));
                }
            }
            _ => {
                // Other browser-level events (e.g. Browser.downloadProgress) go to browser clients.
                let browser_clients: Vec<ClientId> = self
                    .clients
                    .iter()
                    .filter_map(|(&cid, c)| matches!(c.mode, ClientMode::Browser).then_some(cid))
                    .collect();
                let ev = Value::Object(obj.clone());
                for cid in browser_clients {
                    self.send_to_client(cid, &ev);
                }
            }
        }
    }

    fn dispatch_target_update(&mut self, target_id: &str, info: &Value) {
        let url_allowed = self.is_target_info_allowed(info);
        let ttype = Self::target_type(info);

        enum ClientAction {
            Created(ClientId),
            Changed(ClientId),
            Destroyed(ClientId),
        }

        let mut actions = Vec::new();
        let mut auto_attaches: Vec<(ClientId, bool)> = Vec::new();

        for (&cid, client) in &mut self.clients {
            if client.discover_targets {
                let visible = url_allowed
                    && matches_target_filter(client.discover_filter.as_deref(), ttype, false);
                let was_known = client.known_targets.contains(target_id);
                match (was_known, visible) {
                    (false, true) => {
                        client.known_targets.insert(target_id.to_string());
                        actions.push(ClientAction::Created(cid));
                    }
                    (true, true) => {
                        actions.push(ClientAction::Changed(cid));
                    }
                    (true, false) => {
                        client.known_targets.remove(target_id);
                        actions.push(ClientAction::Destroyed(cid));
                    }
                    (false, false) => {}
                }
            }

            if url_allowed {
                if let Some(ref cfg) = client.auto_attach {
                    if matches_target_filter(cfg.filter.as_deref(), ttype, true)
                        && client.auto_attached_targets.insert(target_id.to_string())
                    {
                        auto_attaches.push((cid, cfg.flatten));
                    }
                }
            }
        }

        for action in actions {
            match action {
                ClientAction::Created(cid) => {
                    self.send_to_client(
                        cid,
                        &json!({
                            "method": "Target.targetCreated",
                            "params": { "targetInfo": info }
                        }),
                    );
                }
                ClientAction::Changed(cid) => {
                    self.send_to_client(
                        cid,
                        &json!({
                            "method": "Target.targetInfoChanged",
                            "params": { "targetInfo": info }
                        }),
                    );
                }
                ClientAction::Destroyed(cid) => {
                    self.send_to_client(
                        cid,
                        &json!({
                            "method": "Target.targetDestroyed",
                            "params": { "targetId": target_id }
                        }),
                    );
                }
            }
        }

        for (cid, flatten) in auto_attaches {
            let uid = self.send_internal(
                "Target.attachToTarget",
                json!({ "targetId": target_id, "flatten": flatten }),
                None,
                InternalOp::AutoAttachOne {
                    client_id: cid,
                    target_id: target_id.to_string(),
                    batch_id: None,
                },
            );
            self.pending_attaches.push_back(PendingAttach {
                upstream_id: uid,
                client_id: cid,
                target_id: Some(target_id.to_string()),
                kind: AttachKind::AutoAttach,
                attached_event_forwarded: false,
                rejected_by_filter: false,
            });
        }
    }
}

struct SharedHttpContext {
    bound_port: u16,
    relay_id: String,
    token: Option<String>,
    hub_tx: mpsc::Sender<HubMsg>,
    verbose: bool,
}

async fn handle_tcp_connection(mut stream: TcpStream, ctx: Arc<SharedHttpContext>) {
    let _ = stream.set_nodelay(true);

    let req = match read_http_request(&mut stream).await {
        Ok(Some(r)) => r,
        Ok(None) => return,
        Err(reject) => {
            let _ = write_reject_response(&mut stream, &reject).await;
            return;
        }
    };

    let auth = match validate_request_security(&req, ctx.bound_port, ctx.token.as_deref()) {
        Ok(a) => a,
        Err(reject) => {
            let _ = write_reject_response(&mut stream, &reject).await;
            return;
        }
    };

    let token_suffix = if auth.via_query {
        ctx.token
            .as_deref()
            .map(|t| format!("?token={t}"))
            .unwrap_or_default()
    } else {
        String::new()
    };

    if req.is_websocket_upgrade() {
        handle_ws_upgrade(stream, req, ctx).await;
        return;
    }

    match req.path.as_str() {
        "/json/version" => {
            let (tx, rx) = oneshot::channel();
            if ctx
                .hub_tx
                .send(HubMsg::HttpVersion { reply_tx: tx })
                .await
                .is_err()
            {
                let _ = write_reject_response(
                    &mut stream,
                    &HttpReject {
                        status: 503,
                        reason: "Service Unavailable",
                        message: "relay actor stopped".to_string(),
                        www_authenticate: false,
                    },
                )
                .await;
                return;
            }
            match tokio::time::timeout(Duration::from_secs(5), rx).await {
                Ok(Ok(ver)) => {
                    let body = json!({
                        "Browser": ver.product,
                        "Protocol-Version": ver.protocol_version,
                        "User-Agent": ver.user_agent,
                        "V8-Version": ver.js_version,
                        "WebKit-Version": ver.revision,
                        "webSocketDebuggerUrl": format!(
                            "ws://127.0.0.1:{}/devtools/browser/{}{}",
                            ctx.bound_port, ctx.relay_id, token_suffix
                        ),
                    })
                    .to_string();
                    let _ = write_json_response(&mut stream, 200, "OK", &body, false).await;
                }
                _ => {
                    let _ = write_reject_response(
                        &mut stream,
                        &HttpReject {
                            status: 502,
                            reason: "Bad Gateway",
                            message: "upstream unavailable".to_string(),
                            www_authenticate: false,
                        },
                    )
                    .await;
                }
            }
        }
        "/json/list" | "/json" => {
            let (tx, rx) = oneshot::channel();
            if ctx
                .hub_tx
                .send(HubMsg::HttpListTargets { reply_tx: tx })
                .await
                .is_err()
            {
                let _ = write_reject_response(
                    &mut stream,
                    &HttpReject {
                        status: 503,
                        reason: "Service Unavailable",
                        message: "relay actor stopped".to_string(),
                        www_authenticate: false,
                    },
                )
                .await;
                return;
            }
            match tokio::time::timeout(Duration::from_secs(5), rx).await {
                Ok(Ok(Ok(targets))) => {
                    let items: Vec<Value> = targets
                        .into_iter()
                        .map(|t| {
                            let tid = t
                                .get("targetId")
                                .and_then(Value::as_str)
                                .unwrap_or("")
                                .to_string();
                            let ttype = t
                                .get("type")
                                .and_then(Value::as_str)
                                .unwrap_or("page")
                                .to_string();
                            let title = t
                                .get("title")
                                .and_then(Value::as_str)
                                .unwrap_or("")
                                .to_string();
                            let url = t
                                .get("url")
                                .and_then(Value::as_str)
                                .unwrap_or("")
                                .to_string();
                            json!({
                                "id": tid,
                                "type": ttype,
                                "title": title,
                                "url": url,
                                "description": "",
                                "webSocketDebuggerUrl": format!(
                                    "ws://127.0.0.1:{}/devtools/page/{}{}",
                                    ctx.bound_port, tid, token_suffix
                                ),
                            })
                        })
                        .collect();
                    let body = Value::Array(items).to_string();
                    let _ = write_json_response(&mut stream, 200, "OK", &body, false).await;
                }
                _ => {
                    let _ = write_reject_response(
                        &mut stream,
                        &HttpReject {
                            status: 502,
                            reason: "Bad Gateway",
                            message: "failed to query upstream targets".to_string(),
                            www_authenticate: false,
                        },
                    )
                    .await;
                }
            }
        }
        "/cdp-relay/status" => {
            let (tx, rx) = oneshot::channel();
            if ctx
                .hub_tx
                .send(HubMsg::HttpStatus { reply_tx: tx })
                .await
                .is_err()
            {
                let _ = write_reject_response(
                    &mut stream,
                    &HttpReject {
                        status: 503,
                        reason: "Service Unavailable",
                        message: "relay actor stopped".to_string(),
                        www_authenticate: false,
                    },
                )
                .await;
                return;
            }
            match tokio::time::timeout(Duration::from_secs(5), rx).await {
                Ok(Ok(st)) => {
                    let body = json!({
                        "ok": true,
                        "pid": st.pid,
                        "listen_addr": st.listen_addr,
                        "ws_url": st.ws_url,
                        "upstream_connected": st.upstream_connected,
                        "clients": st.clients,
                        "sessions": st.sessions,
                        "browser_contexts": st.browser_contexts,
                        "no_focus": st.no_focus,
                        "emulate_focus": st.emulate_focus,
                        "token_required": st.token_required,
                        "uptime_seconds": st.uptime_seconds,
                    })
                    .to_string();
                    let _ = write_json_response(&mut stream, 200, "OK", &body, false).await;
                }
                _ => {
                    let _ = write_reject_response(
                        &mut stream,
                        &HttpReject {
                            status: 503,
                            reason: "Service Unavailable",
                            message: "status unavailable".to_string(),
                            www_authenticate: false,
                        },
                    )
                    .await;
                }
            }
        }
        _ => {
            let _ = write_reject_response(
                &mut stream,
                &HttpReject::not_found(format!("unknown endpoint: {}", req.path)),
            )
            .await;
        }
    }
}

enum WsEndpoint {
    Browser,
    Page(String),
}

fn parse_ws_endpoint(path: &str) -> Option<WsEndpoint> {
    if path == "/" || path == "/devtools/browser" {
        return Some(WsEndpoint::Browser);
    }
    if let Some(rest) = path.strip_prefix("/devtools/browser/") {
        if !rest.is_empty() && !rest.contains('/') {
            return Some(WsEndpoint::Browser);
        }
    }
    if let Some(rest) = path.strip_prefix("/devtools/page/") {
        if !rest.is_empty() && !rest.contains('/') {
            return Some(WsEndpoint::Page(rest.to_string()));
        }
    }
    None
}

async fn handle_ws_upgrade(
    mut stream: TcpStream,
    req: crate::http::ParsedHttpRequest,
    ctx: Arc<SharedHttpContext>,
) {
    let Some(endpoint) = parse_ws_endpoint(&req.path) else {
        let _ = write_reject_response(
            &mut stream,
            &HttpReject::not_found(format!("unknown WebSocket path: {}", req.path)),
        )
        .await;
        return;
    };

    if let WsEndpoint::Page(ref target_id) = endpoint {
        let (tx, rx) = oneshot::channel();
        if ctx
            .hub_tx
            .send(HubMsg::CheckPageTargetAllowed {
                target_id: target_id.clone(),
                reply_tx: tx,
            })
            .await
            .is_err()
        {
            let _ = write_reject_response(
                &mut stream,
                &HttpReject {
                    status: 503,
                    reason: "Service Unavailable",
                    message: "relay actor stopped".to_string(),
                    www_authenticate: false,
                },
            )
            .await;
            return;
        }
        match tokio::time::timeout(Duration::from_secs(5), rx).await {
            Ok(Ok(Ok(true))) => {}
            Ok(Ok(Ok(false))) => {
                let _ = write_reject_response(
                    &mut stream,
                    &HttpReject::forbidden("target is excluded by URL filter"),
                )
                .await;
                return;
            }
            _ => {
                let _ = write_reject_response(
                    &mut stream,
                    &HttpReject {
                        status: 502,
                        reason: "Bad Gateway",
                        message: "failed to check target URL filter".to_string(),
                        www_authenticate: false,
                    },
                )
                .await;
                return;
            }
        }
    }

    let prefixed = PrefixedStream::new(req.raw, stream);
    let ws = match tokio_tungstenite::accept_async_with_config(prefixed, Some(relay_ws_config()))
        .await
    {
        Ok(ws) => ws,
        Err(err) => {
            if ctx.verbose {
                eprintln!("chrome-cdp-relay: WebSocket handshake failed: {err}");
            }
            return;
        }
    };

    let (mut ws_sink, mut ws_stream) = ws.split();
    let (out_tx, mut out_rx) = mpsc::channel::<Message>(CLIENT_OUTBOUND_CAPACITY);

    let (id_tx, id_rx) = oneshot::channel();
    let reg_msg = match endpoint {
        WsEndpoint::Browser => HubMsg::RegisterBrowserClient {
            tx: out_tx.clone(),
            reply_tx: id_tx,
        },
        WsEndpoint::Page(target_id) => HubMsg::RegisterPageClient {
            target_id,
            tx: out_tx.clone(),
            reply_tx: id_tx,
        },
    };
    if ctx.hub_tx.send(reg_msg).await.is_err() {
        return;
    }
    let Ok(client_id) = id_rx.await else {
        return;
    };

    let writer = tokio::spawn(async move {
        while let Some(msg) = out_rx.recv().await {
            if ws_sink.send(msg).await.is_err() {
                break;
            }
        }
        let _ = ws_sink.close().await;
    });

    while let Some(frame) = ws_stream.next().await {
        match frame {
            Ok(Message::Text(txt)) => {
                if ctx
                    .hub_tx
                    .send(HubMsg::ClientText {
                        client_id,
                        text: txt.to_string(),
                    })
                    .await
                    .is_err()
                {
                    break;
                }
            }
            Ok(Message::Ping(payload)) => {
                let _ = out_tx.try_send(Message::Pong(payload));
            }
            Ok(Message::Pong(_)) => {}
            Ok(Message::Close(_)) | Err(_) => break,
            Ok(Message::Binary(_)) | Ok(Message::Frame(_)) => {}
        }
    }

    let _ = ctx
        .hub_tx
        .send(HubMsg::ClientDisconnected { client_id })
        .await;
    drop(out_tx);
    let _ = writer.await;
}

pub struct RunningRelay {
    pub bound_addr: SocketAddr,
    pub state: RelayStateFile,
    pub handle: JoinHandle<Result<(), String>>,
}

/// Start the CDP multiplexer relay with explicit discovery parameters (used by CLI & tests).
pub async fn start_relay_with_discovery(
    config: Config,
    config_dirs: Vec<PathBuf>,
    fallback_http_url: String,
    mut shutdown_rx: watch::Receiver<bool>,
) -> Result<RunningRelay, String> {
    let url_filter = UrlFilter::compile(&config.include_urls, &config.exclude_urls)?;

    let state_path = match config.state_file {
        Some(p) => p,
        None => default_state_file_path()?,
    };

    let token = if config.no_token {
        None
    } else {
        Some(random_hex(32)?)
    };
    let relay_id = random_hex(16)?;

    // Connect ONCE upstream before binding/advertising the relay.
    let (upstream_ws_url, upstream_ws): (String, UpstreamWs) = connect_upstream(
        config.chrome.as_deref(),
        &config_dirs,
        &fallback_http_url,
        config.verbose,
    )
    .await?;

    // Bind strictly loopback 127.0.0.1:<port>.
    let bind_addr = SocketAddr::from(([127, 0, 0, 1], config.port));
    let listener = TcpListener::bind(bind_addr)
        .await
        .map_err(|e| format!("failed to bind {bind_addr}: {e}"))?;
    let bound_addr = listener
        .local_addr()
        .map_err(|e| format!("failed to query local address: {e}"))?;

    let http_url = format!("http://127.0.0.1:{}", bound_addr.port());
    let ws_url = format!(
        "ws://127.0.0.1:{}/devtools/browser/{}",
        bound_addr.port(),
        relay_id
    );

    let state = RelayStateFile {
        pid: std::process::id(),
        host: "127.0.0.1".to_string(),
        port: bound_addr.port(),
        http_url,
        ws_url: ws_url.clone(),
        token: token.clone(),
        token_required: token.is_some(),
        upstream_ws_url,
        started_at: now_rfc3339(),
    };

    let (mut upstream_sink, mut upstream_stream) = upstream_ws.split();
    let (upstream_tx, mut upstream_rx) = mpsc::channel::<Message>(UPSTREAM_OUTBOUND_CAPACITY);
    let (hub_tx, mut hub_rx) = mpsc::channel::<HubMsg>(HUB_CHANNEL_CAPACITY);

    let upstream_writer = tokio::spawn(async move {
        while let Some(msg) = upstream_rx.recv().await {
            if upstream_sink.send(msg).await.is_err() {
                break;
            }
        }
        let _ = upstream_sink.close().await;
    });

    let mut actor = RelayActor::new(
        bound_addr,
        ws_url,
        config.no_focus,
        config.emulate_focus,
        token.is_some(),
        config.verbose,
        url_filter,
        upstream_tx.clone(),
    );

    let (ver_tx, ver_rx) = oneshot::channel();
    let (tgt_tx, tgt_rx) = oneshot::channel();
    actor.trigger_startup_bootstrap(ver_tx, tgt_tx);

    // Wait briefly for initial Browser.getVersion + Target.getTargets bootstrap so
    // /json/version and target cache are populated before state.json is published.
    let bootstrap_deadline = tokio::time::Instant::now() + Duration::from_secs(2);
    let mut ver_done = false;
    let mut tgt_done = false;
    let mut ver_rx = ver_rx;
    let mut tgt_rx = tgt_rx;
    while !(ver_done && tgt_done) {
        tokio::select! {
            _ = tokio::time::sleep_until(bootstrap_deadline) => break,
            _ = &mut ver_rx, if !ver_done => { ver_done = true; }
            _ = &mut tgt_rx, if !tgt_done => { tgt_done = true; }
            frame = upstream_stream.next() => {
                match frame {
                    Some(Ok(Message::Text(txt))) => actor.handle_upstream_text(&txt),
                    Some(Ok(Message::Ping(p))) => { let _ = upstream_tx.try_send(Message::Pong(p)); }
                    Some(Ok(Message::Pong(_))) => {}
                    Some(Ok(Message::Close(_))) | None => {
                        return Err("upstream WebSocket closed during startup bootstrap".to_string());
                    }
                    Some(Err(err)) => {
                        return Err(format!("upstream WebSocket error during startup bootstrap: {err}"));
                    }
                    Some(Ok(_)) => {}
                }
            }
        }
    }

    // Write state.json atomically (0700 dir / 0600 file) once upstream & listener are ready.
    let mut state_guard = StateFileGuard::write(state_path, &state)?;

    let http_ctx = Arc::new(SharedHttpContext {
        bound_port: bound_addr.port(),
        relay_id,
        token,
        hub_tx: hub_tx.clone(),
        verbose: config.verbose,
    });

    let mut accept_shutdown = shutdown_rx.clone();
    let (accept_stop_tx, mut accept_stop_rx) = oneshot::channel::<()>();
    let accept_task = tokio::spawn(async move {
        loop {
            tokio::select! {
                _ = &mut accept_stop_rx => break,
                changed = accept_shutdown.changed() => {
                    if changed.is_err() || *accept_shutdown.borrow() {
                        break;
                    }
                }
                accepted = listener.accept() => {
                    match accepted {
                        Ok((stream, _peer)) => {
                            let c = Arc::clone(&http_ctx);
                            tokio::spawn(handle_tcp_connection(stream, c));
                        }
                        Err(_) => {
                            tokio::time::sleep(Duration::from_millis(50)).await;
                        }
                    }
                }
            }
        }
    });

    let handle = tokio::spawn(async move {
        let outcome: Result<(), String> = loop {
            tokio::select! {
                changed = shutdown_rx.changed() => {
                    if changed.is_err() || *shutdown_rx.borrow() {
                        break Ok(());
                    }
                }
                maybe_msg = hub_rx.recv() => {
                    match maybe_msg {
                        Some(msg) => actor.handle_hub_msg(msg),
                        None => break Ok(()),
                    }
                }
                frame = upstream_stream.next() => {
                    match frame {
                        Some(Ok(Message::Text(txt))) => actor.handle_upstream_text(&txt),
                        Some(Ok(Message::Ping(p))) => {
                            let _ = upstream_tx.try_send(Message::Pong(p));
                        }
                        Some(Ok(Message::Pong(_))) => {}
                        Some(Ok(Message::Close(_))) | None => {
                            break Err("upstream browser WebSocket connection closed".to_string());
                        }
                        Some(Err(err)) => {
                            break Err(format!("upstream browser WebSocket error: {err}"));
                        }
                        Some(Ok(_)) => {}
                    }
                }
            }
        };

        let _ = accept_stop_tx.send(());
        let _ = accept_task.await;
        // Dropping actor drops all downstream client channels, closing client WebSockets.
        drop(actor);
        drop(upstream_tx);
        let _ = upstream_writer.await;
        state_guard.cleanup();
        outcome
    });

    Ok(RunningRelay {
        bound_addr,
        state,
        handle,
    })
}

pub async fn start_relay(
    config: Config,
    shutdown_rx: watch::Receiver<bool>,
) -> Result<RunningRelay, String> {
    start_relay_with_discovery(
        config,
        default_config_dirs(),
        DEFAULT_FALLBACK_HTTP_URL.to_string(),
        shutdown_rx,
    )
    .await
}
