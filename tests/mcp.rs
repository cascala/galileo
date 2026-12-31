//! `galileo mcp`: the Model Context Protocol server, driven as a client would drive it.

use galileo_rs::mcp::Json;
use std::io::{BufRead, BufReader, Write};
use std::process::{Child, ChildStdin, ChildStdout, Command, Stdio};

struct Client {
    child: Child,
    stdin: ChildStdin,
    stdout: BufReader<ChildStdout>,
    id: u32,
}

impl Client {
    fn start(args: &[&str]) -> Client {
        let mut child = Command::new(env!("CARGO_BIN_EXE_galileo"))
            .arg("mcp")
            .args(args)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let stdin = child.stdin.take().unwrap();
        let stdout = BufReader::new(child.stdout.take().unwrap());
        let mut c = Client {
            child,
            stdin,
            stdout,
            id: 0,
        };
        let r = c.request("initialize", r#"{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"test","version":"1"}}"#);
        assert_eq!(
            r.get("result")
                .unwrap()
                .get("protocolVersion")
                .unwrap()
                .as_str(),
            Some("2025-06-18")
        );
        writeln!(
            c.stdin,
            r#"{{"jsonrpc":"2.0","method":"notifications/initialized"}}"#
        )
        .unwrap();
        c
    }

    fn request(&mut self, method: &str, params: &str) -> Json {
        self.id += 1;
        writeln!(
            self.stdin,
            r#"{{"jsonrpc":"2.0","id":{},"method":"{}","params":{}}}"#,
            self.id, method, params
        )
        .unwrap();
        self.stdin.flush().unwrap();
        let mut line = String::new();
        self.stdout.read_line(&mut line).unwrap();
        Json::parse(&line).unwrap()
    }

    /// (text of the first content block, structuredContent, isError, number of images)
    fn call(&mut self, tool: &str, args: &str) -> (String, Json, bool, usize) {
        let r = self.request(
            "tools/call",
            &format!(r#"{{"name":"{}","arguments":{}}}"#, tool, args),
        );
        let r = r.get("result").unwrap().clone();
        let Some(Json::Arr(content)) = r.get("content") else {
            panic!("no content")
        };
        let text = content[0]
            .get("text")
            .unwrap()
            .as_str()
            .unwrap()
            .to_string();
        let images = content
            .iter()
            .filter(|c| c.get("type").and_then(Json::as_str) == Some("image"))
            .count();
        let st = r.get("structuredContent").cloned().unwrap_or(Json::Null);
        (
            text,
            st,
            r.get("isError").unwrap().as_bool().unwrap(),
            images,
        )
    }

    fn exec(&mut self, code: &str) -> (String, Json, bool, usize) {
        self.call(
            "execute",
            &Json::Obj(vec![("code".into(), Json::Str(code.into()))]).dump(),
        )
    }
}

impl Drop for Client {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

#[test]
fn tools_and_resources() {
    let mut c = Client::start(&[]);
    let r = c.request("tools/list", "{}");
    let Some(Json::Arr(tools)) = r.get("result").unwrap().get("tools") else {
        panic!()
    };
    let names: Vec<&str> = tools
        .iter()
        .map(|t| t.get("name").unwrap().as_str().unwrap())
        .collect();
    assert_eq!(
        names,
        ["execute", "inspect", "complete", "reset", "version"]
    );
    let (t, st, err, _) = c.call("version", "{}");
    let v = env!("CARGO_PKG_VERSION");
    assert_eq!(
        (t, err),
        (format!("Galileo {}", galileo_rs::version()), false)
    );
    assert_eq!(st.get("version").unwrap().as_str(), Some(v));
    assert_eq!(
        st.get("build").unwrap().as_str(),
        Some(galileo_rs::version().as_str())
    );
    assert!(galileo_rs::version().starts_with(v));
    let r = c.request("initialize", r#"{"protocolVersion":"2025-06-18"}"#);
    let init = r.get("result").unwrap();
    assert!(
        init.get("instructions")
            .unwrap()
            .as_str()
            .unwrap()
            .contains(v)
    );
    let r = c.request("resources/read", r#"{"uri":"galileo://docs/language"}"#);
    assert!(r.dump().contains("Galileo"));
    let r = c.request("nonsense", "{}");
    assert!(r.get("error").is_some());
}

#[test]
fn execute_keeps_definitions() {
    let mut c = Client::start(&[]);
    let (t, st, err, _) = c.exec("x = 3; x + 7");
    assert_eq!((t.as_str(), err), ("10", false));
    assert_eq!(st.get("status").unwrap().as_str(), Some("ok"));
    let (t, _, _, _) = c.exec("explain = \"off\"; f(t) := t^2;\nf(x)");
    assert_eq!(t, "9");
    let (t, st, err, _) = c.exec("1/(");
    assert!(err && t.starts_with("Syntax error"), "{}", t);
    assert_eq!(
        st.get("error").unwrap().get("name").unwrap().as_str(),
        Some("SyntaxError")
    );
    let (t, _, _, images) = c.exec("plot(sin(x), x, 0, 3)");
    assert_eq!((t.as_str(), images), ("(plot: image 1)", 1));
    let (t, _, _, _) = c.call("inspect", r#"{"name":"solve"}"#);
    assert!(t.contains("solve(f, x)"));
    let (t, _, _, _) = c.call("complete", r#"{"prefix":"eigv"}"#);
    assert_eq!(t, "eigvec");
    c.call("reset", "{}");
    let (t, _, _, _) = c.exec("explain = \"off\"; x");
    assert_eq!(t, "x");
}

#[test]
fn time_limit_keeps_the_session() {
    let mut c = Client::start(&["--timeout", "2"]);
    c.exec("y = 5;");
    let (t, st, err, _) = c.exec("k = 0\nwhile k >= 0\n  k = k + 1\nend");
    assert!(err, "{}", t);
    assert_eq!(st.get("status").unwrap().as_str(), Some("timeout"));
    let (t, _, _, _) = c.exec("y + 1");
    assert_eq!(t, "6");
}

#[test]
fn files_stay_in_memory_or_in_the_folder() {
    let mut c = Client::start(&[]);
    let (t, _, err, _) = c.exec("read(\"/etc/hostname\")");
    assert!(err, "{}", t);

    let dir = std::env::temp_dir().join(format!("galileo-mcp-test-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(dir.join("data.csv"), "1,2\n3,4\n").unwrap();
    let mut c = Client::start(&["--dir", dir.to_str().unwrap()]);
    let (t, _, _, _) = c.exec("explain = \"off\"; det(read(\"data.csv\"))");
    assert_eq!(t, "-2");
    c.exec("save(\"hello\", \"../../out.txt\")");
    // ".." stops at the folder
    assert_eq!(
        std::fs::read_to_string(dir.join("out.txt")).unwrap().trim(),
        "hello"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

// ---------------------------------------------------------------- over HTTP

struct HttpServer {
    child: Child,
    port: u16,
}

impl HttpServer {
    fn start(args: &[&str]) -> HttpServer {
        HttpServer::start_with(args, None)
    }

    fn start_with(args: &[&str], password: Option<&str>) -> HttpServer {
        let mut cmd = Command::new(env!("CARGO_BIN_EXE_galileo"));
        cmd.env_remove("GALILEO_MCP_PASSWORD");
        if let Some(p) = password {
            cmd.env("GALILEO_MCP_PASSWORD", p);
        }
        let mut child = cmd
            .args(["mcp", "--http", "127.0.0.1:0"])
            .args(args)
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        let mut err = BufReader::new(child.stderr.take().unwrap());
        let mut line = String::new();
        err.read_line(&mut line).unwrap();
        // "galileo mcp: serving MCP at http://127.0.0.1:PORT/mcp"
        let port = line
            .rsplit(':')
            .next()
            .and_then(|p| p.trim().strip_suffix("/mcp"))
            .and_then(|p| p.parse().ok())
            .unwrap_or_else(|| panic!("{}", line));
        // keep draining the request log
        std::thread::spawn(move || for _ in err.lines() {});
        HttpServer { child, port }
    }

    /// (status, headers, body) of one request on a fresh connection
    fn send(
        &self,
        method: &str,
        path: &str,
        headers: &[(&str, &str)],
        body: &str,
    ) -> (u16, String, String) {
        use std::io::Read;
        let mut s = std::net::TcpStream::connect(("127.0.0.1", self.port)).unwrap();
        let mut req = format!(
            "{} {} HTTP/1.1\r\nHost: x\r\nConnection: close\r\nContent-Type: application/json\r\nContent-Length: {}\r\n",
            method,
            path,
            body.len()
        );
        for (k, v) in headers {
            req.push_str(&format!("{}: {}\r\n", k, v));
        }
        req.push_str("\r\n");
        req.push_str(body);
        s.write_all(req.as_bytes()).unwrap();
        let mut out = String::new();
        s.read_to_string(&mut out).unwrap();
        let (head, body) = out.split_once("\r\n\r\n").unwrap();
        let status = head[9..12].parse().unwrap();
        (status, head.to_string(), body.to_string())
    }

    fn initialize(&self) -> String {
        let (st, head, body) = self.send("POST", "/mcp", &[], r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-11-25","capabilities":{},"clientInfo":{"name":"test","version":"1"}}}"#);
        assert_eq!(st, 200, "{}", body);
        assert!(
            body.contains("\"protocolVersion\":\"2025-11-25\""),
            "{}",
            body
        );
        head.lines()
            .find_map(|l| l.strip_prefix("Mcp-Session-Id: "))
            .unwrap()
            .to_string()
    }

    fn exec(&self, sid: &str, code: &str) -> (u16, String) {
        let body = format!(
            r#"{{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{{"name":"execute","arguments":{{"code":{}}}}}}}"#,
            Json::Str(code.into()).dump()
        );
        let (st, _, b) = self.send("POST", "/mcp", &[("Mcp-Session-Id", sid)], &body);
        (st, b)
    }
}

impl Drop for HttpServer {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

#[test]
fn http_sessions() {
    let srv = HttpServer::start(&["--sessions", "2"]);
    assert_eq!(srv.send("GET", "/health", &[], "").0, 200);
    let a = srv.initialize();
    let b = srv.initialize();
    assert_ne!(a, b);
    // a notification gets 202 and no body
    let (st, _, body) = srv.send(
        "POST",
        "/mcp",
        &[("Mcp-Session-Id", &a)],
        r#"{"jsonrpc":"2.0","method":"notifications/initialized"}"#,
    );
    assert_eq!((st, body.as_str()), (202, ""));
    // each session keeps its own variables
    srv.exec(&a, "x = 3");
    let (st, body) = srv.exec(&a, "x + 7");
    assert_eq!(st, 200);
    assert!(body.contains(r#""text":"10""#), "{}", body);
    let (_, body) = srv.exec(&b, "x + 7");
    assert!(body.contains(r#""text":"x+7""#), "{}", body);
    // no session, unknown session, a third session pushes out the least recently used (b)
    assert_eq!(
        srv.send(
            "POST",
            "/mcp",
            &[],
            r#"{"jsonrpc":"2.0","id":5,"method":"ping"}"#
        )
        .0,
        400
    );
    assert_eq!(srv.exec("0123", "1").0, 404);
    srv.exec(&a, "1");
    let _c = srv.initialize();
    assert_eq!(srv.exec(&b, "1").0, 404);
    assert_eq!(srv.exec(&a, "x").0, 200);
    // web pages from other origins are refused; GET /mcp is not offered
    assert_eq!(
        srv.send("POST", "/mcp", &[("Origin", "https://example.com")], "{}")
            .0,
        403
    );
    assert_eq!(srv.send("GET", "/mcp", &[], "").0, 405);
    // DELETE closes the session
    assert_eq!(
        srv.send("DELETE", "/mcp", &[("Mcp-Session-Id", &a)], "").0,
        200
    );
    assert_eq!(srv.exec(&a, "x").0, 404);
}

#[test]
fn http_allowed_origin_and_time_limit() {
    let srv = HttpServer::start(&["--allow-origin", "https://example.com", "--timeout", "2"]);
    assert_eq!(
        srv.send("GET", "/health", &[("Origin", "https://example.com")], "")
            .0,
        200
    );
    let a = srv.initialize();
    srv.exec(&a, "y = 5");
    let (st, body) = srv.exec(&a, "k = 0\nwhile k >= 0\n  k = k + 1\nend");
    assert_eq!(st, 200);
    assert!(body.contains(r#""status":"timeout""#), "{}", body);
    let (_, body) = srv.exec(&a, "y");
    assert!(body.contains(r#""text":"5""#), "{}", body);
}

fn header<'a>(head: &'a str, name: &str) -> &'a str {
    head.lines()
        .find_map(|l| {
            let (k, v) = l.split_once(": ")?;
            k.eq_ignore_ascii_case(name).then_some(v)
        })
        .unwrap_or("")
}

fn field(body: &str, key: &str) -> String {
    Json::parse(body)
        .unwrap()
        .get(key)
        .and_then(Json::as_str)
        .unwrap()
        .to_string()
}

#[test]
fn http_needs_a_password_off_this_computer() {
    let out = Command::new(env!("CARGO_BIN_EXE_galileo"))
        .args(["mcp", "--http", "0.0.0.0:0"])
        .env_remove("GALILEO_MCP_PASSWORD")
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(2));
    assert!(String::from_utf8_lossy(&out.stderr).contains("without sign-in"));
}

#[test]
fn http_sign_in_with_a_password() {
    let srv = HttpServer::start_with(
        &["--url", "https://galileo.example.com"],
        Some("correct horse battery"),
    );
    // no token: 401 pointing at the metadata
    let (st, head, _) = srv.send(
        "POST",
        "/mcp",
        &[],
        r#"{"jsonrpc":"2.0","id":1,"method":"ping"}"#,
    );
    assert_eq!(st, 401);
    assert!(header(&head, "WWW-Authenticate").contains(
        r#"resource_metadata="https://galileo.example.com/.well-known/oauth-protected-resource""#
    ));
    let (_, _, meta) = srv.send("GET", "/.well-known/oauth-protected-resource", &[], "");
    assert_eq!(field(&meta, "resource"), "https://galileo.example.com/mcp");
    let (_, _, meta) = srv.send("GET", "/.well-known/oauth-authorization-server", &[], "");
    assert_eq!(
        field(&meta, "token_endpoint"),
        "https://galileo.example.com/token"
    );
    assert!(meta.contains(r#""code_challenge_methods_supported":["S256"]"#));
    assert!(meta.contains(r#""authorization_response_iss_parameter_supported":true"#));

    // register: Claude's callback is fine, a stranger's is not
    let (st, _, _) = srv.send(
        "POST",
        "/register",
        &[],
        r#"{"redirect_uris":["https://evil.example/cb"]}"#,
    );
    assert_eq!(st, 400);
    let (st, _, reg) = srv.send(
        "POST",
        "/register",
        &[],
        r#"{"client_name":"Claude","redirect_uris":["https://claude.ai/api/mcp/auth_callback"]}"#,
    );
    assert_eq!(st, 201);
    let client = field(&reg, "client_id");
    // ChatGPT's callback is fine too
    let (st, _, _) = srv.send(
        "POST",
        "/register",
        &[],
        r#"{"client_name":"ChatGPT","redirect_uris":["https://chatgpt.com/connector_platform_oauth_redirect"]}"#,
    );
    assert_eq!(st, 201);

    // the password page, then the password (RFC 7636 appendix B verifier and challenge)
    let query = format!(
        "response_type=code&client_id={}&redirect_uri=https%3A%2F%2Fclaude.ai%2Fapi%2Fmcp%2Fauth_callback\
&code_challenge=E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM&code_challenge_method=S256&state=xyz",
        client
    );
    let (st, _, page) = srv.send("GET", &format!("/authorize?{}", query), &[], "");
    assert_eq!(st, 200);
    assert!(page.contains("type=\"password\"") && page.contains("claude.ai"));
    let (st, _, _) = srv.send(
        "POST",
        "/authorize",
        &[],
        &format!("{}&password=nope", query),
    );
    assert_eq!(st, 401);
    let (st, head, _) = srv.send(
        "POST",
        "/authorize",
        &[],
        &format!("{}&password=correct+horse+battery", query),
    );
    assert_eq!(st, 302);
    let to = header(&head, "Location");
    assert!(
        to.starts_with("https://claude.ai/api/mcp/auth_callback?code="),
        "{}",
        to
    );
    assert!(
        to.ends_with("&state=xyz&iss=https%3A%2F%2Fgalileo.example.com"),
        "{}",
        to
    );
    let code = to.split("code=").nth(1).unwrap().split('&').next().unwrap();

    // a wrong verifier is refused; the right one gives tokens
    let swap = |verifier: &str| {
        format!(
            "grant_type=authorization_code&code={}&redirect_uri=https%3A%2F%2Fclaude.ai%2Fapi%2Fmcp%2Fauth_callback&client_id={}&code_verifier={}",
            code, client, verifier
        )
    };
    let (st, _, body) = srv.send("POST", "/token", &[], &swap("wrong"));
    assert_eq!((st, field(&body, "error").as_str()), (400, "invalid_grant"));
    let (st, _, body) = srv.send(
        "POST",
        "/token",
        &[],
        &swap("dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk"),
    );
    assert_eq!(st, 200, "{}", body);
    let access = field(&body, "access_token");
    let refresh = field(&body, "refresh_token");

    // the token opens /mcp; a refresh gives a new one
    let bearer = format!("Bearer {}", access);
    let (st, _, _) = srv.send("POST", "/mcp", &[("Authorization", &bearer)], r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-11-25","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}"#);
    assert_eq!(st, 200);
    let (st, _, _) = srv.send(
        "POST",
        "/mcp",
        &[("Authorization", &format!("{}x", bearer))],
        "{}",
    );
    assert_eq!(st, 401);
    let (st, _, body) = srv.send(
        "POST",
        "/token",
        &[],
        &format!("grant_type=refresh_token&refresh_token={}", refresh),
    );
    assert_eq!(st, 200);
    assert!(!field(&body, "access_token").is_empty());
    // an access token is not a refresh token
    let (st, _, _) = srv.send(
        "POST",
        "/token",
        &[],
        &format!("grant_type=refresh_token&refresh_token={}", access),
    );
    assert_eq!(st, 400);
}

/// How many blocks of a type the reply to some code has
fn blocks(c: &mut Client, code: &str, kind: &str) -> usize {
    let args = Json::Obj(vec![("code".into(), Json::Str(code.into()))]).dump();
    let r = c.request(
        "tools/call",
        &format!(r#"{{"name":"execute","arguments":{}}}"#, args),
    );
    let Some(Json::Arr(content)) = r.get("result").unwrap().get("content") else {
        panic!("no content")
    };
    content
        .iter()
        .filter(|b| b.get("type").and_then(Json::as_str) == Some(kind))
        .count()
}

#[test]
fn a_sound_is_sent_when_the_client_can_take_it() {
    let short = "tones([440 550], [1/2 1/2])";
    let long = "tones([440 550], [10 10])";
    let mut c = Client::start(&[]);
    assert_eq!(blocks(&mut c, short, "audio"), 1);
    let (text, st, failed, _) = c.exec(short);
    assert!(text.starts_with("tones([440, 550]") && !failed, "{}", text);
    // the samples are in the audio block only, not again in the structured result
    assert!(st.dump().len() < 1000);
    // too long to send: the text says how to get it
    assert_eq!(blocks(&mut c, long, "audio"), 0);
    assert!(c.exec(long).0.contains("save(s"));
    // the first version of the protocol has no audio
    c.request("initialize", r#"{"protocolVersion":"2024-11-05"}"#);
    assert_eq!(blocks(&mut c, short, "audio"), 0);
}

#[test]
fn http_client_id_and_secret_for_apps_that_ask() {
    let srv = HttpServer::start_with(
        &["--url", "https://galileo.example.com"],
        Some("correct horse battery"),
    );
    let (st, _, page) = srv.send("GET", "/client", &[], "");
    assert_eq!(st, 200);
    assert!(page.contains("type=\"password\""));
    let (st, _, _) = srv.send("POST", "/client", &[], "name=Gemini&password=nope");
    assert_eq!(st, 401);
    let (st, _, page) = srv.send(
        "POST",
        "/client",
        &[],
        "name=Gemini&password=correct+horse+battery",
    );
    assert_eq!(st, 200);
    let shown = |label: &str| {
        let at = page
            .find(&format!("{}<br><input readonly value=\"", label))
            .unwrap();
        let rest = &page[at..];
        let start = rest.find("value=\"").unwrap() + 7;
        rest[start..start + rest[start..].find('"').unwrap()].to_string()
    };
    let (id, secret) = (shown("Client ID"), shown("Client secret"));
    assert_eq!(shown("Token URL"), "https://galileo.example.com/token");
    assert_eq!(
        shown("Authorization URL"),
        "https://galileo.example.com/authorize"
    );

    // Gemini's per-user callback, with no PKCE: fine for a client with a secret
    let redirect = "https%3A%2F%2Foauth-redirect.googleusercontent.com%2Fr%2Fuser_bound_custom-mcp-123-galileo_example_com";
    let query = format!(
        "response_type=code&client_id={}&redirect_uri={}&state=s1&scope=mcp+offline_access",
        id, redirect
    );
    let (st, _, page) = srv.send("GET", &format!("/authorize?{}", query), &[], "");
    assert_eq!(st, 200, "{}", page);
    assert!(page.contains("Gemini"));
    let (st, head, _) = srv.send(
        "POST",
        "/authorize",
        &[],
        &format!("{}&password=correct+horse+battery", query),
    );
    assert_eq!(st, 302);
    let to = header(&head, "Location");
    assert!(to.starts_with("https://oauth-redirect.googleusercontent.com/r/user_bound_custom-mcp-123-galileo_example_com?code="));
    let code = to.split("code=").nth(1).unwrap().split('&').next().unwrap();
    let swap = |extra: &str| {
        format!(
            "grant_type=authorization_code&code={}&redirect_uri={}{}",
            code, redirect, extra
        )
    };
    // the secret is needed: missing or wrong is refused
    let (st, _, body) = srv.send("POST", "/token", &[], &swap(&format!("&client_id={}", id)));
    assert_eq!(
        (st, field(&body, "error").as_str()),
        (401, "invalid_client")
    );
    let (st, _, _) = srv.send(
        "POST",
        "/token",
        &[],
        &swap(&format!("&client_id={}&client_secret=x{}", id, secret)),
    );
    assert_eq!(st, 401);
    // HTTP Basic with the right secret gives tokens
    let basic = format!("Basic {}", base64(&format!("{}:{}", id, secret)));
    let (st, _, body) = srv.send("POST", "/token", &[("Authorization", &basic)], &swap(""));
    assert_eq!(st, 200, "{}", body);
    let refresh = field(&body, "refresh_token");
    // a refresh needs the secret too (here in the form)
    let again = |extra: &str| {
        format!(
            "grant_type=refresh_token&refresh_token={}{}",
            refresh, extra
        )
    };
    let (st, _, _) = srv.send("POST", "/token", &[], &again(""));
    assert_eq!(st, 401);
    let (st, _, body) = srv.send(
        "POST",
        "/token",
        &[],
        &again(&format!("&client_id={}&client_secret={}", id, secret)),
    );
    assert_eq!(st, 200, "{}", body);

    // a client that registered itself still needs PKCE
    let (_, _, reg) = srv.send(
        "POST",
        "/register",
        &[],
        r#"{"redirect_uris":["https://claude.ai/api/mcp/auth_callback"]}"#,
    );
    let public = field(&reg, "client_id");
    let (st, _, _) = srv.send(
        "GET",
        &format!(
            "/authorize?response_type=code&client_id={}&redirect_uri=https%3A%2F%2Fclaude.ai%2Fapi%2Fmcp%2Fauth_callback",
            public
        ),
        &[],
        "",
    );
    assert_eq!(st, 400);
}

/// Standard base64 with padding, for HTTP Basic
fn base64(t: &str) -> String {
    const A: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let b = t.as_bytes();
    let mut out = String::new();
    for c in b.chunks(3) {
        let n = (c[0] as u32) << 16
            | (*c.get(1).unwrap_or(&0) as u32) << 8
            | *c.get(2).unwrap_or(&0) as u32;
        for i in 0..4 {
            if i <= c.len() {
                out.push(A[(n >> (18 - 6 * i) & 63) as usize] as char);
            } else {
                out.push('=');
            }
        }
    }
    out
}
