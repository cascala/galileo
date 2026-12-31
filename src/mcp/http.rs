//! `galileo mcp --http ADDRESS`: the MCP server over Streamable HTTP, so clients that
//! cannot start a local program (claude.ai on the web, phones and tablets) can use a
//! Galileo running on a server.
//!
//! * `POST /mcp` takes one JSON-RPC message (or a batch) and answers with JSON. An
//!   `initialize` request opens a session: the reply carries an `Mcp-Session-Id`
//!   header that the client sends with every later request. Each session is its own
//!   `Server`, with its own engine worker, so clients never see each other's variables.
//! * `DELETE /mcp` closes the session named by `Mcp-Session-Id`.
//! * `GET /mcp` is refused (405): the server never sends messages of its own.
//! * `GET /health` answers `ok`, for container health checks.
//!
//! Plain HTTP/1.1 with keep-alive, a thread per connection. TLS and sign-in are left
//! to what sits in front (a reverse proxy or ingress). Limits: request bodies up to
//! 1 MB, 64 connections at once, `--sessions` sessions (the least recently used one is
//! closed to make room; its client gets 404 and starts a new session, as the protocol
//! says), and sessions unused for `--idle` seconds are closed. A request that carries
//! an `Origin` header not listed with `--allow-origin` is refused, against DNS
//! rebinding from web pages.
//!
//! With a password (`--password-file` or `GALILEO_MCP_PASSWORD`) every `/mcp` request
//! needs an OAuth access token, which `auth.rs` hands out after sign-in. Without one
//! the server only starts on a local address, unless `--no-auth` is given.

use super::auth::{Auth, Reply};
use super::{Json, Options, PROTOCOLS, Server, obj, s};
use std::collections::HashMap;
use std::io::{BufRead, BufReader, Read, Write};
use std::net::{TcpListener, TcpStream};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

const MAX_BODY: usize = 1 << 20;
const MAX_HEAD: usize = 16 * 1024;
const MAX_CONNECTIONS: usize = 64;
/// how long an open connection may wait for its next request
const KEEP_ALIVE: Duration = Duration::from_secs(60);

struct Session {
    server: Mutex<Server>,
    last_used: Mutex<Instant>,
}

struct State {
    o: Options,
    sessions: Mutex<HashMap<String, Arc<Session>>>,
    connections: AtomicUsize,
    auth: Option<Auth>,
}

struct Request {
    method: String,
    path: String,
    query: String,
    headers: Vec<(String, String)>,
    body: Vec<u8>,
}

impl Request {
    fn header(&self, name: &str) -> Option<&str> {
        self.headers
            .iter()
            .find(|(k, _)| k.eq_ignore_ascii_case(name))
            .map(|(_, v)| v.as_str())
    }
}

struct Response {
    status: u16,
    headers: Vec<(&'static str, String)>,
    body: Vec<u8>,
}

impl Response {
    fn text(status: u16, t: &str) -> Response {
        Response {
            status,
            headers: vec![("Content-Type", "text/plain; charset=utf-8".into())],
            body: format!("{}\n", t).into_bytes(),
        }
    }

    fn json(status: u16, j: &Json) -> Response {
        Response {
            status,
            headers: vec![("Content-Type", "application/json".into())],
            body: j.dump().into_bytes(),
        }
    }

    /// A JSON-RPC error that belongs to no request
    fn rpc_error(status: u16, code: i64, message: &str) -> Response {
        Response::json(
            status,
            &obj(vec![
                ("jsonrpc", s("2.0")),
                ("id", Json::Null),
                (
                    "error",
                    obj(vec![
                        ("code", Json::Num(code as f64)),
                        ("message", s(message)),
                    ]),
                ),
            ]),
        )
    }
}

fn reason(status: u16) -> &'static str {
    match status {
        200 => "OK",
        201 => "Created",
        302 => "Found",
        401 => "Unauthorized",
        429 => "Too Many Requests",
        202 => "Accepted",
        400 => "Bad Request",
        403 => "Forbidden",
        404 => "Not Found",
        405 => "Method Not Allowed",
        408 => "Request Timeout",
        413 => "Content Too Large",
        431 => "Request Header Fields Too Large",
        500 => "Internal Server Error",
        501 => "Not Implemented",
        503 => "Service Unavailable",
        _ => "",
    }
}

/// A new session id: 128 random bits from the system, in hex
fn new_session_id() -> Result<String, String> {
    let mut b = [0u8; 16];
    std::fs::File::open("/dev/urandom")
        .and_then(|mut f| f.read_exact(&mut b))
        .map_err(|e| format!("no random numbers for session ids: {}", e))?;
    Ok(b.iter().map(|x| format!("{:02x}", x)).collect())
}

// ---------------------------------------------------------------- reading requests

/// One line ending in \n (the \r\n or \n is removed), counting toward `budget`
fn read_line(r: &mut impl BufRead, budget: &mut usize) -> Result<Option<String>, u16> {
    let mut line = Vec::new();
    let n = r
        .take(*budget as u64 + 1)
        .read_until(b'\n', &mut line)
        .map_err(|_| 408u16)?;
    if n == 0 {
        return Ok(None);
    }
    if n > *budget || !line.ends_with(b"\n") {
        return Err(if n > *budget { 431 } else { 400 });
    }
    *budget -= n;
    line.pop();
    if line.ends_with(b"\r") {
        line.pop();
    }
    String::from_utf8(line).map(Some).map_err(|_| 400)
}

/// The next request on the connection, None when the client closed it.
/// Errors are the HTTP status to answer with before closing.
fn read_request(r: &mut impl BufRead) -> Result<Option<Request>, u16> {
    let mut budget = MAX_HEAD;
    // tolerate empty lines between requests
    let first = loop {
        match read_line(r, &mut budget)? {
            None => return Ok(None),
            Some(l) if l.is_empty() => continue,
            Some(l) => break l,
        }
    };
    let mut parts = first.split_whitespace();
    let (Some(method), Some(target), Some(version)) = (parts.next(), parts.next(), parts.next())
    else {
        return Err(400);
    };
    if !version.starts_with("HTTP/1.") {
        return Err(400);
    }
    let (path, query) = target.split_once('?').unwrap_or((target, ""));
    let (path, query) = (path.to_string(), query.to_string());
    let mut headers = vec![];
    loop {
        let l = read_line(r, &mut budget)?.ok_or(400u16)?;
        if l.is_empty() {
            break;
        }
        let (k, v) = l.split_once(':').ok_or(400u16)?;
        headers.push((k.trim().to_string(), v.trim().to_string()));
    }
    let mut req = Request {
        method: method.to_string(),
        path,
        query,
        headers,
        body: vec![],
    };
    let chunked = req
        .header("Transfer-Encoding")
        .is_some_and(|t| t.to_ascii_lowercase().contains("chunked"));
    if chunked {
        loop {
            let mut b = 1024;
            let size_line = read_line(r, &mut b)?.ok_or(400u16)?;
            let size = usize::from_str_radix(size_line.split(';').next().unwrap_or("").trim(), 16)
                .map_err(|_| 400u16)?;
            if size == 0 {
                // trailers, up to the empty line
                while !read_line(r, &mut b)?.ok_or(400u16)?.is_empty() {}
                break;
            }
            if req.body.len() + size > MAX_BODY {
                return Err(413);
            }
            let start = req.body.len();
            req.body.resize(start + size, 0);
            r.read_exact(&mut req.body[start..]).map_err(|_| 400u16)?;
            let mut b2 = 2;
            if read_line(r, &mut b2)?.is_none_or(|l| !l.is_empty()) {
                return Err(400);
            }
        }
    } else if let Some(len) = req.header("Content-Length") {
        let len: usize = len.parse().map_err(|_| 400u16)?;
        if len > MAX_BODY {
            return Err(413);
        }
        req.body.resize(len, 0);
        r.read_exact(&mut req.body).map_err(|_| 400u16)?;
    }
    Ok(Some(req))
}

fn write_response(w: &mut impl Write, resp: &Response, keep_alive: bool) -> std::io::Result<()> {
    let mut head = format!("HTTP/1.1 {} {}\r\n", resp.status, reason(resp.status));
    for (k, v) in &resp.headers {
        head.push_str(&format!("{}: {}\r\n", k, v));
    }
    head.push_str(&format!("Content-Length: {}\r\n", resp.body.len()));
    head.push_str(if keep_alive {
        "Connection: keep-alive\r\n\r\n"
    } else {
        "Connection: close\r\n\r\n"
    });
    w.write_all(head.as_bytes())?;
    w.write_all(&resp.body)?;
    w.flush()
}

// ---------------------------------------------------------------- sessions

impl State {
    fn session(&self, id: &str) -> Option<Arc<Session>> {
        self.sessions.lock().unwrap().get(id).cloned()
    }

    /// Open a session, closing the least recently used one if there is no room
    fn open(&self) -> Result<(String, Arc<Session>), String> {
        let id = new_session_id()?;
        let sess = Arc::new(Session {
            server: Mutex::new(Server {
                o: self.o.clone(),
                worker: None,
                audio: false,
                history: vec![],
            }),
            last_used: Mutex::new(Instant::now()),
        });
        let mut all = self.sessions.lock().unwrap();
        while all.len() >= self.o.sessions {
            let oldest = all
                .iter()
                .min_by_key(|(_, s)| *s.last_used.lock().unwrap())
                .map(|(k, _)| k.clone());
            match oldest {
                Some(k) => {
                    eprintln!("galileo mcp: session {} closed to make room", short(&k));
                    all.remove(&k);
                }
                None => break,
            }
        }
        all.insert(id.clone(), sess.clone());
        Ok((id, sess))
    }

    /// Close sessions nobody used for --idle seconds
    fn reap(&self) {
        let idle = Duration::from_secs_f64(self.o.idle);
        let mut all = self.sessions.lock().unwrap();
        all.retain(|k, s| {
            let keep = s.last_used.lock().unwrap().elapsed() < idle;
            if !keep {
                eprintln!("galileo mcp: session {} closed after being idle", short(k));
            }
            keep
        });
    }
}

fn short(id: &str) -> &str {
    &id[..id.len().min(8)]
}

// ---------------------------------------------------------------- answering

/// Run the message(s) in a session; None when nothing needs an answer
fn run(server: &mut Server, msg: &Json) -> Option<Json> {
    match msg {
        Json::Arr(batch) => {
            let r: Vec<Json> = batch.iter().filter_map(|m| server.handle(m)).collect();
            (!r.is_empty()).then_some(Json::Arr(r))
        }
        m => server.handle(m),
    }
}

fn answer(reply: Option<Json>) -> Response {
    match reply {
        Some(r) => Response::json(200, &r),
        None => Response {
            status: 202,
            headers: vec![],
            body: vec![],
        },
    }
}

/// The address clients reach this server at, without a trailing /
fn base_url(state: &State, req: &Request) -> String {
    if let Some(u) = &state.o.url {
        return u.clone();
    }
    let proto = req
        .header("X-Forwarded-Proto")
        .and_then(|p| p.split(',').next())
        .map_or("http", str::trim);
    let host = req
        .header("X-Forwarded-Host")
        .or(req.header("Host"))
        .unwrap_or("localhost");
    format!("{}://{}", proto, host)
}

fn from_reply(r: Reply) -> Response {
    let mut headers = vec![("Content-Type", r.content_type.to_string())];
    headers.extend(r.headers);
    Response {
        status: r.status,
        headers,
        body: r.body.into_bytes(),
    }
}

/// The sign-in endpoints, when a password is set
fn sign_in(auth: &Auth, base: &str, req: &Request) -> Option<Response> {
    let body = || String::from_utf8_lossy(&req.body).into_owned();
    Some(from_reply(match (req.method.as_str(), req.path.as_str()) {
        (
            "GET",
            "/.well-known/oauth-protected-resource" | "/.well-known/oauth-protected-resource/mcp",
        ) => auth.resource_metadata(base),
        (
            "GET",
            "/.well-known/oauth-authorization-server"
            | "/.well-known/oauth-authorization-server/mcp",
        ) => auth.server_metadata(base),
        ("POST", "/register") => auth.register(&body()),
        ("GET", "/authorize") => auth.authorize_page(&req.query),
        ("POST", "/authorize") => auth.authorize_submit(&body(), base),
        ("POST", "/token") => auth.token(&body(), req.header("Authorization")),
        ("GET", "/client") => auth.client_page(),
        ("POST", "/client") => auth.client_submit(&body(), base),
        _ => return None,
    }))
}

fn handle(state: &State, req: &Request) -> Response {
    if let Some(auth) = &state.auth {
        if let Some(r) = sign_in(auth, &base_url(state, req), req) {
            return r;
        }
    }
    if req.path == "/mcp" {
        if let Some(origin) = req.header("Origin") {
            let origin = origin.trim_end_matches('/');
            if !state.o.origins.iter().any(|o| o == origin || o == "*") {
                return Response::text(403, "origin not allowed (see galileo mcp --allow-origin)");
            }
        }
        if let Some(auth) = &state.auth
            && !auth.allows(req.header("Authorization"))
        {
            let mut r = Response::rpc_error(401, -32001, "sign-in required");
            r.headers.push(auth.challenge(&base_url(state, req)));
            return r;
        }
    }
    match (req.method.as_str(), req.path.as_str()) {
        ("GET" | "HEAD", "/health") => Response::text(200, "ok"),
        ("GET", "/mcp") => {
            let mut r = Response::text(405, "this server sends no messages of its own");
            r.headers.push(("Allow", "POST, DELETE".into()));
            r
        }
        ("DELETE", "/mcp") => match req.header("Mcp-Session-Id") {
            Some(id) if state.sessions.lock().unwrap().remove(id).is_some() => {
                Response::text(200, "session closed")
            }
            _ => Response::text(404, "no such session"),
        },
        ("POST", "/mcp") => post(state, req),
        (_, "/mcp") => {
            let mut r = Response::text(405, "use POST");
            r.headers.push(("Allow", "POST, DELETE".into()));
            r
        }
        _ => Response::text(404, "not found; the MCP endpoint is /mcp"),
    }
}

fn post(state: &State, req: &Request) -> Response {
    if let Some(v) = req.header("MCP-Protocol-Version")
        && !PROTOCOLS.contains(&v)
    {
        return Response::rpc_error(400, -32600, &format!("unsupported protocol version {}", v));
    }
    let Ok(text) = std::str::from_utf8(&req.body) else {
        return Response::rpc_error(400, -32700, "parse error: the body is not UTF-8");
    };
    let msg = match Json::parse(text) {
        Ok(m) => m,
        Err(e) => return Response::rpc_error(400, -32700, &format!("parse error: {}", e)),
    };
    let is_init = msg.get("method").and_then(Json::as_str) == Some("initialize");
    if is_init {
        let (id, sess) = match state.open() {
            Ok(x) => x,
            Err(e) => return Response::rpc_error(500, -32603, &e),
        };
        let reply = run(&mut sess.server.lock().unwrap(), &msg);
        let mut r = answer(reply);
        r.headers.push(("Mcp-Session-Id", id));
        return r;
    }
    let Some(id) = req.header("Mcp-Session-Id") else {
        return Response::rpc_error(
            400,
            -32600,
            "missing Mcp-Session-Id header; start with initialize",
        );
    };
    let Some(sess) = state.session(id) else {
        return Response::rpc_error(404, -32001, "session not found; initialize again");
    };
    *sess.last_used.lock().unwrap() = Instant::now();
    let reply = run(&mut sess.server.lock().unwrap(), &msg);
    *sess.last_used.lock().unwrap() = Instant::now();
    answer(reply)
}

fn connection(state: Arc<State>, stream: TcpStream) {
    let peer = stream
        .peer_addr()
        .map(|a| a.to_string())
        .unwrap_or_default();
    let _ = stream.set_read_timeout(Some(KEEP_ALIVE));
    let _ = stream.set_write_timeout(Some(Duration::from_secs(30)));
    let Ok(mut out) = stream.try_clone() else {
        return;
    };
    let mut input = BufReader::new(stream);
    loop {
        let req = match read_request(&mut input) {
            Ok(Some(r)) => r,
            Ok(None) | Err(408) => break,
            Err(status) => {
                let _ = write_response(&mut out, &Response::text(status, reason(status)), false);
                break;
            }
        };
        let t0 = Instant::now();
        let resp = handle(&state, &req);
        let close = req
            .header("Connection")
            .is_some_and(|c| c.eq_ignore_ascii_case("close"));
        eprintln!(
            "galileo mcp: {} {} {} -> {} in {} ms",
            peer,
            req.method,
            req.path,
            resp.status,
            t0.elapsed().as_millis()
        );
        if write_response(&mut out, &resp, !close).is_err() || close {
            break;
        }
    }
}

/// Serve until the process is stopped. Returns the exit code.
pub(super) fn serve(o: Options) -> i32 {
    let addr = o.http.clone().unwrap_or_default();
    if let Err(e) = new_session_id() {
        eprintln!("galileo mcp: {}", e);
        return 1;
    }
    let password = match &o.password_file {
        Some(f) => match std::fs::read_to_string(f) {
            Ok(t) => Some(t.lines().next().unwrap_or("").to_string()),
            Err(e) => {
                eprintln!("galileo mcp: --password-file {}: {}", f.display(), e);
                return 1;
            }
        },
        None => std::env::var("GALILEO_MCP_PASSWORD").ok(),
    };
    let password = password.filter(|p| !p.is_empty());
    if password.as_ref().is_some_and(|p| p.chars().count() < 12) {
        eprintln!("galileo mcp: the password needs at least 12 characters");
        return 1;
    }
    let local =
        addr.starts_with("127.") || addr.starts_with("localhost:") || addr.starts_with("[::1]:");
    if password.is_none() && !local && !o.no_auth {
        eprintln!(
            "galileo mcp: refusing to serve {} without sign-in: set a password with \
             --password-file or GALILEO_MCP_PASSWORD, or pass --no-auth",
            addr
        );
        return 2;
    }
    let auth = password.map(|p| Auth::new(&p, o.redirects.clone()));
    let listener = match TcpListener::bind(&addr) {
        Ok(l) => l,
        Err(e) => {
            eprintln!("galileo mcp: cannot listen on {}: {}", addr, e);
            return 1;
        }
    };
    let shown = listener.local_addr().map(|a| a.to_string()).unwrap_or(addr);
    eprintln!("galileo mcp: serving MCP at http://{}/mcp", shown);
    eprintln!(
        "galileo mcp: sign-in {}",
        if auth.is_some() {
            "with a password"
        } else {
            "off"
        }
    );
    let state = Arc::new(State {
        o,
        sessions: Mutex::new(HashMap::new()),
        connections: AtomicUsize::new(0),
        auth,
    });
    let reaper = state.clone();
    std::thread::spawn(move || {
        loop {
            std::thread::sleep(Duration::from_secs(30));
            reaper.reap();
        }
    });
    for stream in listener.incoming() {
        let Ok(mut stream) = stream else { continue };
        if state.connections.load(Ordering::SeqCst) >= MAX_CONNECTIONS {
            let _ = write_response(
                &mut stream,
                &Response::text(503, "too many connections"),
                false,
            );
            continue;
        }
        state.connections.fetch_add(1, Ordering::SeqCst);
        let st = state.clone();
        std::thread::spawn(move || {
            connection(st.clone(), stream);
            st.connections.fetch_sub(1, Ordering::SeqCst);
        });
    }
    0
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reads_requests() {
        let raw = b"POST /mcp?x=1 HTTP/1.1\r\nHost: a\r\nContent-Length: 2\r\n\r\n{}\
GET /health HTTP/1.1\r\n\r\n";
        let mut r = BufReader::new(&raw[..]);
        let a = read_request(&mut r).unwrap().unwrap();
        assert_eq!((a.method.as_str(), a.path.as_str()), ("POST", "/mcp"));
        assert_eq!(a.body, b"{}");
        assert_eq!(a.header("host"), Some("a"));
        let b = read_request(&mut r).unwrap().unwrap();
        assert_eq!(b.path, "/health");
        assert!(read_request(&mut r).unwrap().is_none());
    }

    #[test]
    fn reads_chunked_bodies() {
        let raw = b"POST /mcp HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n3\r\n{\"a\r\n4\r\n\":1}\r\n0\r\n\r\n";
        let mut r = BufReader::new(&raw[..]);
        assert_eq!(read_request(&mut r).unwrap().unwrap().body, b"{\"a\":1}");
    }

    #[test]
    fn refuses_oversized_requests() {
        let raw = format!(
            "POST /mcp HTTP/1.1\r\nContent-Length: {}\r\n\r\n",
            MAX_BODY + 1
        );
        assert_eq!(
            read_request(&mut BufReader::new(raw.as_bytes())).err(),
            Some(413)
        );
        let raw = format!("GET / HTTP/1.1\r\nX: {}\r\n\r\n", "a".repeat(MAX_HEAD));
        assert_eq!(
            read_request(&mut BufReader::new(raw.as_bytes())).err(),
            Some(431)
        );
    }
}
