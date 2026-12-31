use std::io::{BufRead, BufReader, Read, Write};
use std::process::{Child, ChildStdin, ChildStdout, Command, Stdio};

use serde_json::{Value, json};
use tower_lsp_server::ls_types::Uri;

/// How long the client waits for one message before failing the test.
const RECEIVE_TIMEOUT: std::time::Duration = std::time::Duration::from_secs(20);

/// Wait for the server to exit, failing the test after `RECEIVE_TIMEOUT`.
fn wait_for_exit(child: &mut Child) {
    let deadline = std::time::Instant::now() + RECEIVE_TIMEOUT;
    loop {
        match child.try_wait().expect("wait for server") {
            Some(status) => return assert!(status.success(), "server exit: {status}"),
            None if std::time::Instant::now() > deadline => {
                let _ = child.kill();
                panic!("server still running {RECEIVE_TIMEOUT:?} after exit");
            }
            None => std::thread::sleep(std::time::Duration::from_millis(20)),
        }
    }
}

struct LspProcess {
    child: Child,
    stdin: ChildStdin,
    messages: std::sync::mpsc::Receiver<Value>,
}

fn read_message(stdout: &mut BufReader<ChildStdout>) -> Option<Value> {
    let mut content_length = None;
    loop {
        let mut line = String::new();
        stdout.read_line(&mut line).ok()?;
        if line.is_empty() {
            return None;
        }
        if line == "\r\n" || line == "\n" {
            break;
        }
        if let Some(value) = line.strip_prefix("Content-Length:") {
            content_length = Some(value.trim().parse::<usize>().unwrap());
        }
    }
    let mut body = vec![0; content_length.expect("Content-Length header")];
    stdout.read_exact(&mut body).ok()?;
    Some(serde_json::from_slice(&body).expect("parse JSON-RPC message"))
}

impl LspProcess {
    fn spawn() -> Self {
        let mut child = Command::new(env!("CARGO_BIN_EXE_clearhead-lsp"))
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()
            .expect("start clearhead-lsp");
        let stdin = child.stdin.take().expect("server stdin");
        let mut stdout = BufReader::new(child.stdout.take().expect("server stdout"));
        let (tx, messages) = std::sync::mpsc::channel();
        std::thread::spawn(move || {
            while let Some(message) = read_message(&mut stdout) {
                if tx.send(message).is_err() {
                    break;
                }
            }
        });
        Self {
            child,
            stdin,
            messages,
        }
    }

    fn send(&mut self, message: Value) {
        let body = serde_json::to_vec(&message).expect("serialize JSON-RPC message");
        write!(self.stdin, "Content-Length: {}\r\n\r\n", body.len()).unwrap();
        self.stdin.write_all(&body).unwrap();
        self.stdin.flush().unwrap();
    }

    fn receive(&mut self) -> Value {
        use std::sync::mpsc::RecvTimeoutError::*;
        match self.messages.recv_timeout(RECEIVE_TIMEOUT) {
            Ok(message) => message,
            Err(Timeout) => panic!("no message from the server within {RECEIVE_TIMEOUT:?}"),
            Err(Disconnected) => panic!("server exited before sending a message"),
        }
    }

    fn receive_until(&mut self, predicate: impl Fn(&Value) -> bool) -> Value {
        loop {
            let message = self.receive();
            if predicate(&message) {
                return message;
            }
        }
    }

    fn stop(mut self) {
        self.send(json!({"jsonrpc": "2.0", "id": 99, "method": "shutdown", "params": null}));
        let shutdown = self.receive_until(|message| message.get("id") == Some(&json!(99)));
        assert_eq!(shutdown.get("result"), Some(&Value::Null));
        self.send(json!({"jsonrpc": "2.0", "method": "exit", "params": null}));
        drop(self.stdin);
        wait_for_exit(&mut self.child);
    }
}

#[test]
fn stdio_lifecycle_diagnostics_formatting_and_save() {
    let temp = tempfile::tempdir().unwrap();
    let project = temp.path().join("project");
    let charters = project.join(".clearhead/charters");
    std::fs::create_dir_all(&charters).unwrap();
    let source = charters.join("next.actions");
    std::fs::write(&source, "[ ] First\n").unwrap();
    // Declare the root Active so its one open Action is admitted; otherwise
    // the New default (specifications/charters.md) adds an unrelated
    // "new-charter-open-actions" diagnostic that this test isn't about.
    std::fs::write(
        charters.join("README.md"),
        "---\nid: 019f733d-4612-7770-af8f-c6e1da5214aa\nalias: project\nstate: Active\n---\n# Project\n",
    )
    .unwrap();

    let root_uri = Uri::from_file_path(&project).unwrap().to_string();
    let source_uri = Uri::from_file_path(&source).unwrap().to_string();
    let mut lsp = LspProcess::spawn();

    lsp.send(json!({
        "jsonrpc": "2.0",
        "id": 1,
        "method": "initialize",
        "params": {
            "capabilities": {},
            "workspaceFolders": [{"uri": root_uri, "name": "project"}]
        }
    }));
    let initialize = lsp.receive_until(|message| message.get("id") == Some(&json!(1)));
    assert_eq!(
        initialize.pointer("/result/serverInfo/name"),
        Some(&json!("clearhead-lsp"))
    );
    assert_eq!(
        initialize.pointer("/result/capabilities/textDocumentSync"),
        Some(&json!(1))
    );
    assert_eq!(
        initialize.pointer("/result/capabilities/documentFormattingProvider"),
        Some(&json!(true))
    );
    lsp.send(json!({"jsonrpc": "2.0", "method": "initialized", "params": {}}));

    lsp.send(json!({
        "jsonrpc": "2.0",
        "method": "textDocument/didOpen",
        "params": {
            "textDocument": {
                "uri": source_uri,
                "languageId": "actions",
                "version": 1,
                "text": "[ ] First"
            }
        }
    }));
    let diagnostics = lsp.receive_until(|message| {
        message.get("method") == Some(&json!("textDocument/publishDiagnostics"))
    });
    assert!(
        diagnostics["params"]["diagnostics"]
            .as_array()
            .is_some_and(|items| !items.is_empty()),
        "missing UUID should produce a diagnostic: {diagnostics}"
    );

    let saved_text = "[ ] First #019f733d-4612-7770-af8f-c6e1da5214bb";
    lsp.send(json!({
        "jsonrpc": "2.0",
        "method": "textDocument/didChange",
        "params": {
            "textDocument": {"uri": source_uri, "version": 2},
            "contentChanges": [{"text": saved_text}]
        }
    }));
    let changed_diagnostics = lsp.receive_until(|message| {
        message.get("method") == Some(&json!("textDocument/publishDiagnostics"))
    });
    assert_eq!(
        changed_diagnostics["params"]["diagnostics"],
        json!([]),
        "persisted UUID should clear diagnostics"
    );

    std::fs::write(&source, format!("{saved_text}\n")).unwrap();
    lsp.send(json!({
        "jsonrpc": "2.0",
        "method": "textDocument/didSave",
        "params": {"textDocument": {"uri": source_uri}}
    }));
    // didSave republishes diagnostics. Consume that notification before a
    // later didChange so it cannot be mistaken for the change's diagnostics.
    lsp.receive_until(|message| {
        message.get("method") == Some(&json!("textDocument/publishDiagnostics"))
    });

    lsp.send(json!({
        "jsonrpc": "2.0",
        "id": 2,
        "method": "textDocument/formatting",
        "params": {
            "textDocument": {"uri": source_uri},
            "options": {"tabSize": 4, "insertSpaces": true}
        }
    }));
    let formatting = lsp.receive_until(|message| message.get("id") == Some(&json!(2)));
    assert!(
        formatting["result"]
            .as_array()
            .is_some_and(|edits| !edits.is_empty()),
        "formatting should return a text edit: {formatting}"
    );

    let sidecar = clearhead_core::workspace::sidecar::sidecar_path(&source);
    assert!(sidecar.exists(), "didSave should stamp the action sidecar");
    assert!(
        !clearhead_core::completed_actions_path(&source).exists(),
        "didSave must not archive an editor-owned buffer"
    );

    // Historical destructive shape: a half-typed link lets generic recovery
    // span into the next action. Diagnostics remain available, but formatting
    // must return no full-document edit while that recovery evidence exists.
    let malformed = concat!(
        "[ ] Read [[docs|https://example.com\n",
        "[ ] Next #019f0000-0000-7000-8000-000000000001",
    );
    lsp.send(json!({
        "jsonrpc": "2.0",
        "method": "textDocument/didChange",
        "params": {
            "textDocument": {"uri": source_uri, "version": 3},
            "contentChanges": [{"text": malformed}]
        }
    }));
    let malformed_diagnostics = lsp.receive_until(|message| {
        message.get("method") == Some(&json!("textDocument/publishDiagnostics"))
    });
    assert!(
        malformed_diagnostics["params"]["diagnostics"]
            .as_array()
            .is_some_and(|items| items.iter().any(|item| item["severity"] == json!(1))),
        "incomplete link should produce an error diagnostic: {malformed_diagnostics}"
    );

    lsp.send(json!({
        "jsonrpc": "2.0",
        "method": "textDocument/didSave",
        "params": {"textDocument": {"uri": source_uri}}
    }));
    lsp.send(json!({
        "jsonrpc": "2.0",
        "id": 3,
        "method": "textDocument/formatting",
        "params": {
            "textDocument": {"uri": source_uri},
            "options": {"tabSize": 4, "insertSpaces": true}
        }
    }));
    let refused = lsp.receive_until(|message| message.get("id") == Some(&json!(3)));
    assert_eq!(
        refused["result"],
        Value::Null,
        "untrusted source must not receive a formatting edit: {refused}"
    );
    let sidecar_content = std::fs::read_to_string(&sidecar).unwrap();
    assert!(
        !sidecar_content.contains("019f0000-0000-7000-8000-000000000001"),
        "didSave must not persist UUID attachment from recovered source: {sidecar_content}"
    );

    // didClose releases document state and clears any lingering diagnostics: the
    // server no longer owns a closed file's truth.
    lsp.send(json!({
        "jsonrpc": "2.0",
        "method": "textDocument/didClose",
        "params": {"textDocument": {"uri": source_uri}}
    }));
    let closed_diagnostics = lsp.receive_until(|message| {
        message.get("method") == Some(&json!("textDocument/publishDiagnostics"))
    });
    assert_eq!(
        closed_diagnostics["params"]["diagnostics"],
        json!([]),
        "didClose must clear diagnostics for the closed document: {closed_diagnostics}"
    );

    lsp.stop();
}

#[test]
fn stdio_root_anchor_state_gates_child_charter_diagnostics() {
    // The reserved root anchor (`README.md` + `next.actions`) is now every
    // workspace's single parent charter. Its `state` frontmatter must gate
    // descendants exactly like any other charter's state does — exercised
    // here through the real root anchor and the stdio protocol, not a
    // synthetic "root.md" stand-in.
    let temp = tempfile::tempdir().unwrap();
    let project = temp.path().join("project");
    let charters = project.join(".clearhead/charters");
    std::fs::create_dir_all(&charters).unwrap();
    std::fs::write(
        charters.join("README.md"),
        "---\nid: 01951111-0000-7000-0000-0000000000a0\nalias: workspace-root\nstate: New\n---\n# Root\n",
    )
    .unwrap();
    std::fs::write(charters.join("next.actions"), "").unwrap();
    std::fs::write(
        charters.join("child.md"),
        "---\nid: 01951111-0000-7000-0000-0000000000a1\nalias: child\nparent: workspace-root\nstate: Active\n---\n# Child\n",
    )
    .unwrap();
    let child_actions = charters.join("child.actions");
    let child_text = "[ ] Do work #01951111-0000-7000-0000-0000000000a2\n";
    std::fs::write(&child_actions, child_text).unwrap();

    let root_uri = Uri::from_file_path(&project).unwrap().to_string();
    let child_uri = Uri::from_file_path(&child_actions).unwrap().to_string();
    let mut lsp = LspProcess::spawn();

    lsp.send(json!({
        "jsonrpc": "2.0",
        "id": 1,
        "method": "initialize",
        "params": {
            "capabilities": {},
            "workspaceFolders": [{"uri": root_uri, "name": "project"}]
        }
    }));
    lsp.receive_until(|message| message.get("id") == Some(&json!(1)));
    lsp.send(json!({"jsonrpc": "2.0", "method": "initialized", "params": {}}));

    lsp.send(json!({
        "jsonrpc": "2.0",
        "method": "textDocument/didOpen",
        "params": {
            "textDocument": {
                "uri": child_uri,
                "languageId": "actions",
                "version": 1,
                "text": child_text
            }
        }
    }));
    let diagnostics = lsp.receive_until(|message| {
        message.get("method") == Some(&json!("textDocument/publishDiagnostics"))
    });
    let codes: Vec<&str> = diagnostics["params"]["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter_map(|d| d["code"].as_str())
        .collect();
    assert!(
        codes.contains(&"active-charter-under-inactive-ancestor"),
        "an Active child beneath the New root anchor should be flagged through the LSP: {diagnostics}"
    );

    lsp.stop();
}

#[test]
fn stdio_multiple_workspace_folders_route_by_path_despite_identical_root_anchor_names() {
    // Every workspace's root anchor is now literally `next.actions` +
    // `README.md` — the unified-root model intentionally makes every root
    // share the same filenames. Routing a document to its workspace must
    // therefore stay purely path-based; if it ever keyed off charter name or
    // alias instead, a multi-root client (any editor with more than one
    // workspace folder open) would silently blend two unrelated workspaces.
    let temp = tempfile::tempdir().unwrap();

    let alpha = temp.path().join("alpha");
    let alpha_charters = alpha.join(".clearhead/charters");
    std::fs::create_dir_all(&alpha_charters).unwrap();
    std::fs::write(
        alpha_charters.join("README.md"),
        "---\nid: 01951111-0000-7000-0000-0000000000b0\nalias: alpha-root\nstate: New\n---\n# Alpha\n",
    )
    .unwrap();
    std::fs::write(alpha_charters.join("next.actions"), "").unwrap();
    std::fs::write(
        alpha_charters.join("child.md"),
        "---\nid: 01951111-0000-7000-0000-0000000000b1\nalias: alpha-child\nparent: alpha-root\nstate: Active\n---\n# Alpha child\n",
    )
    .unwrap();
    let alpha_child_actions = alpha_charters.join("child.actions");
    let alpha_child_text = "[ ] Alpha work #01951111-0000-7000-0000-0000000000b2\n";
    std::fs::write(&alpha_child_actions, alpha_child_text).unwrap();

    let beta = temp.path().join("beta");
    let beta_charters = beta.join(".clearhead/charters");
    std::fs::create_dir_all(&beta_charters).unwrap();
    std::fs::write(
        beta_charters.join("README.md"),
        "---\nid: 01951111-0000-7000-0000-0000000000c0\nalias: beta-root\nstate: Active\n---\n# Beta\n",
    )
    .unwrap();
    std::fs::write(beta_charters.join("next.actions"), "").unwrap();
    std::fs::write(
        beta_charters.join("child.md"),
        "---\nid: 01951111-0000-7000-0000-0000000000c1\nalias: beta-child\nparent: beta-root\nstate: Active\n---\n# Beta child\n",
    )
    .unwrap();
    let beta_child_actions = beta_charters.join("child.actions");
    let beta_child_text = "[ ] Beta work #01951111-0000-7000-0000-0000000000c2\n";
    std::fs::write(&beta_child_actions, beta_child_text).unwrap();

    let alpha_uri = Uri::from_file_path(&alpha).unwrap().to_string();
    let beta_uri = Uri::from_file_path(&beta).unwrap().to_string();
    let alpha_child_uri = Uri::from_file_path(&alpha_child_actions)
        .unwrap()
        .to_string();
    let beta_child_uri = Uri::from_file_path(&beta_child_actions)
        .unwrap()
        .to_string();
    let mut lsp = LspProcess::spawn();

    lsp.send(json!({
        "jsonrpc": "2.0",
        "id": 1,
        "method": "initialize",
        "params": {
            "capabilities": {},
            "workspaceFolders": [
                {"uri": alpha_uri, "name": "alpha"},
                {"uri": beta_uri, "name": "beta"}
            ]
        }
    }));
    lsp.receive_until(|message| message.get("id") == Some(&json!(1)));
    lsp.send(json!({"jsonrpc": "2.0", "method": "initialized", "params": {}}));

    lsp.send(json!({
        "jsonrpc": "2.0",
        "method": "textDocument/didOpen",
        "params": {
            "textDocument": {
                "uri": alpha_child_uri,
                "languageId": "actions",
                "version": 1,
                "text": alpha_child_text
            }
        }
    }));
    let alpha_diagnostics = lsp.receive_until(|message| {
        message.get("method") == Some(&json!("textDocument/publishDiagnostics"))
            && message["params"]["uri"] == json!(alpha_child_uri)
    });
    let alpha_codes: Vec<&str> = alpha_diagnostics["params"]["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter_map(|d| d["code"].as_str())
        .collect();
    assert!(
        alpha_codes.contains(&"active-charter-under-inactive-ancestor"),
        "alpha's own gating finding should surface: {alpha_diagnostics}"
    );

    lsp.send(json!({
        "jsonrpc": "2.0",
        "method": "textDocument/didOpen",
        "params": {
            "textDocument": {
                "uri": beta_child_uri,
                "languageId": "actions",
                "version": 1,
                "text": beta_child_text
            }
        }
    }));
    let beta_diagnostics = lsp.receive_until(|message| {
        message.get("method") == Some(&json!("textDocument/publishDiagnostics"))
            && message["params"]["uri"] == json!(beta_child_uri)
    });
    assert_eq!(
        beta_diagnostics["params"]["diagnostics"],
        json!([]),
        "beta must stay unaffected by alpha despite sharing next.actions/README.md filenames: {beta_diagnostics}"
    );

    lsp.stop();
}

fn open(lsp: &mut LspProcess, uri: &str, text: &str) {
    lsp.send(json!({
        "jsonrpc": "2.0",
        "method": "textDocument/didOpen",
        "params": {"textDocument": {
            "uri": uri, "languageId": "actions", "version": 1, "text": text
        }}
    }));
}

/// The hover card at the first character of `token` on `line`.
fn hover_at(
    lsp: &mut LspProcess,
    uri: &str,
    text: &str,
    line: usize,
    token: &str,
) -> Option<String> {
    let source_line = text.lines().nth(line).unwrap();
    let before = &source_line[..source_line.find(token).unwrap()];
    lsp.send(json!({
        "jsonrpc": "2.0",
        "id": 2,
        "method": "textDocument/hover",
        "params": {
            "textDocument": {"uri": uri},
            "position": {"line": line, "character": before.encode_utf16().count()}
        }
    }));
    let response = lsp.receive_until(|message| message.get("id") == Some(&json!(2)));
    assert!(response.get("error").is_none(), "{response}");
    response["result"]["contents"]["value"]
        .as_str()
        .map(str::to_string)
}

#[test]
fn stdio_hover_shows_the_notes_of_the_entity_under_the_cursor() {
    let temp = tempfile::tempdir().unwrap();
    let project = temp.path().join("project");
    let charters = project.join(".clearhead/charters");
    std::fs::create_dir_all(&charters).unwrap();
    std::fs::write(
        charters.join("README.md"),
        "---\nid: 01951111-0000-7000-0000-0000000000d0\nalias: home\nstate: Active\n---\n# Home\n",
    )
    .unwrap();
    let source = charters.join("next.actions");
    let text = concat!(
        "[ ] First =first #01951111-0000-7000-0000-0000000000d1\n",
        "[ ] Café 🦀 second <first *home #01951111-0000-7000-0000-0000000000d2\n",
        "[ ] Third <missing #01951111-0000-7000-0000-0000000000d3\n",
        "    >[ ] Child #01951111-0000-7000-0000-0000000000d4\n",
        "[ ] Quiet #01951111-0000-7000-0000-0000000000d5\n",
    );
    std::fs::write(&source, text).unwrap();
    let note = |text: &str| json!([{"at": "2026-12-29T08:51:00Z", "by": "ada", "text": text}]);
    std::fs::write(
        clearhead_core::workspace::sidecar::sidecar_path(&source),
        json!({"notes": {
            "01951111-0000-7000-0000-0000000000d0": note("on home"),
            "01951111-0000-7000-0000-0000000000d1": note("on first"),
            "01951111-0000-7000-0000-0000000000d2": note("on second"),
            "01951111-0000-7000-0000-0000000000d3": note("on third"),
            "01951111-0000-7000-0000-0000000000d4": note("on child"),
            "01951111-0000-7000-0000-0000000000d6": note("on habit"),
            "01951111-0000-7000-0000-0000000000d7": note("on step"),
        }})
        .to_string(),
    )
    .unwrap();

    let root_uri = Uri::from_file_path(&project).unwrap().to_string();
    let source_uri = Uri::from_file_path(&source).unwrap().to_string();
    let mut lsp = LspProcess::spawn();
    lsp.send(json!({
        "jsonrpc": "2.0",
        "id": 1,
        "method": "initialize",
        "params": {
            "capabilities": {},
            "workspaceFolders": [{"uri": root_uri, "name": "project"}]
        }
    }));
    let initialize = lsp.receive_until(|message| message.get("id") == Some(&json!(1)));
    assert_eq!(
        initialize.pointer("/result/capabilities/hoverProvider"),
        Some(&json!(true))
    );
    lsp.send(json!({"jsonrpc": "2.0", "method": "initialized", "params": {}}));
    open(&mut lsp, &source_uri, text);

    let mut hover = |line, token| hover_at(&mut lsp, &source_uri, text, line, token);
    let card = |text: &str| Some(format!("### 2026-12-29 08:51 UTC by ada\n\n{text}"));

    assert_eq!(hover(0, "First"), card("on first"));
    assert_eq!(hover(1, "second"), card("on second"));
    // A reference names its target, from its sigil to its last character,
    // even after characters whose UTF-16 and byte widths differ.
    assert_eq!(hover(1, "<first"), card("on first"));
    assert_eq!(hover(1, "t *home"), card("on first"));
    assert_eq!(hover(1, "*home"), card("on home"));
    assert_eq!(hover(1, "#0195"), card("on second"));
    // An unresolved reference must not show its own action's notes.
    assert_eq!(hover(2, "missing"), None);
    assert_eq!(hover(2, "Third"), card("on third"));
    assert_eq!(hover(3, "Child"), card("on child"));
    assert_eq!(hover(4, "Quiet"), None);

    // In a Habit file, a step's references reach its sibling template steps.
    let habits = charters.join("next.habits.actions");
    let habits_uri = Uri::from_file_path(&habits).unwrap().to_string();
    let habits_text = concat!(
        "[ ] Review @2026-11-05T08:00 R:FREQ=DAILY #01951111-0000-7000-0000-0000000000d6\n",
        "    >[ ] Collect =collect #01951111-0000-7000-0000-0000000000d7\n",
        "    >[ ] Decide <collect #01951111-0000-7000-0000-0000000000d8\n",
    );
    std::fs::write(&habits, habits_text).unwrap();
    open(&mut lsp, &habits_uri, habits_text);
    assert_eq!(
        hover_at(&mut lsp, &habits_uri, habits_text, 0, "Review"),
        card("on habit")
    );
    assert_eq!(
        hover_at(&mut lsp, &habits_uri, habits_text, 2, "<collect"),
        card("on step")
    );

    lsp.stop();
}

/// Run a session with the given client capabilities and return every message
/// the server sent up to its shutdown response. The client answers each
/// request from the server; with `await_refresh` it first waits for the
/// server to ask for an inlay-hint refresh.
fn session_messages(capabilities: Value, await_refresh: bool) -> Vec<Value> {
    let mut lsp = LspProcess::spawn();
    let mut seen = Vec::new();
    lsp.send(json!({
        "jsonrpc": "2.0", "id": 1, "method": "initialize",
        "params": {"capabilities": capabilities, "workspaceFolders": []}
    }));
    lsp.receive_until(|m| m.get("id") == Some(&json!(1)));
    lsp.send(json!({"jsonrpc": "2.0", "method": "initialized", "params": {}}));
    lsp.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": []}
    }));
    let mut shutdown_sent = false;
    loop {
        if !shutdown_sent && (!await_refresh || requested(&seen, "workspace/inlayHint/refresh")) {
            lsp.send(json!({"jsonrpc": "2.0", "id": 99, "method": "shutdown", "params": null}));
            shutdown_sent = true;
        }
        let message = lsp.receive();
        // A request from the server: answer it as a client that supports it.
        if let (Some(id), Some(_)) = (message.get("id"), message.get("method")) {
            lsp.send(json!({"jsonrpc": "2.0", "id": id, "result": null}));
        }
        let done = message.get("id") == Some(&json!(99)) && message.get("method").is_none();
        seen.push(message);
        if done {
            break;
        }
    }
    lsp.send(json!({"jsonrpc": "2.0", "method": "exit", "params": null}));
    drop(lsp.stdin);
    wait_for_exit(&mut lsp.child);
    seen
}

fn requested(seen: &[Value], method: &str) -> bool {
    seen.iter().any(|m| m.get("method") == Some(&json!(method)))
}

#[test]
fn stdio_server_asks_only_for_what_the_client_supports() {
    let seen = session_messages(json!({}), false);
    assert!(!requested(&seen, "client/registerCapability"), "{seen:?}");
    assert!(!requested(&seen, "workspace/inlayHint/refresh"), "{seen:?}");
}

#[test]
fn stdio_server_registers_a_watcher_and_refreshes_hints_when_supported() {
    let seen = session_messages(
        json!({"workspace": {
            "didChangeWatchedFiles": {"dynamicRegistration": true},
            "inlayHint": {"refreshSupport": true}
        }}),
        true,
    );
    assert!(requested(&seen, "client/registerCapability"), "{seen:?}");
    assert!(requested(&seen, "workspace/inlayHint/refresh"), "{seen:?}");
}
