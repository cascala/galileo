//! Sign-in for `galileo mcp --http`: a small OAuth 2.1 authorization server with one
//! password, so claude.ai (web, desktop, phone, tablet), Claude Code, ChatGPT and
//! Gemini can connect to a Galileo on your own server.
//!
//! What a client sees, as the MCP authorization spec and Claude's connectors expect:
//!
//! 1. `POST /mcp` without a token gets 401 and a `WWW-Authenticate` header pointing at
//!    `/.well-known/oauth-protected-resource` (RFC 9728), which names this server as
//!    its own authorization server (`/.well-known/oauth-authorization-server`, RFC 8414).
//! 2. The client registers itself at `/register` (RFC 7591, public client, no secret).
//! 3. The person is sent to `/authorize`, types the password, and is sent back to the
//!    client's redirect address with a code and `iss` (RFC 9207). Only Claude's
//!    callbacks (`https://claude.ai/api/mcp/auth_callback`, `https://claude.com/...`),
//!    ChatGPT's (`https://chatgpt.com/connector_platform_oauth_redirect`,
//!    `https://chatgpt.com/connector/oauth/{id}`), Gemini's
//!    (`https://oauth-redirect.googleusercontent.com/r/{id}`,
//!    `https://vertexaisearch.cloud.google.com/oauth-redirect`) and loopback addresses
//!    (Claude Code, MCP Inspector) are accepted, plus any `--redirect`.
//! 4. The client trades the code (with its PKCE S256 verifier) at `/token` for an
//!    access token (1 hour) and a refresh token (30 days, a new one on each refresh).
//!
//! Apps that cannot register themselves and ask for a client ID and secret (Gemini)
//! get them at `/client`, after the password: a confidential client that may use any
//! of the allowed redirect addresses, sends its secret to `/token` (in the form or as
//! HTTP Basic), and may leave out PKCE.
//!
//! Nothing is stored: client ids, codes and tokens are signed with HMAC-SHA256 under a
//! key derived from the password, so they survive a restart, and changing the
//! password signs everyone out. Wrong passwords are slowed down and limited to 10 a
//! minute in all.

use super::Json;
use std::sync::Mutex;
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

const ACCESS_SECS: u64 = 3600;
const REFRESH_SECS: u64 = 30 * 24 * 3600;
const CODE_SECS: u64 = 300;
const MAX_FAILURES_PER_MINUTE: usize = 10;
const SCOPE: &str = "mcp";
const KNOWN_CALLBACKS: [&str; 4] = [
    "https://claude.ai/api/mcp/auth_callback",
    "https://claude.com/api/mcp/auth_callback",
    "https://chatgpt.com/connector_platform_oauth_redirect",
    GEMINI_ENTERPRISE_CALLBACK,
];
/// ChatGPT's per-connector callback, followed by an id
const CHATGPT_CALLBACK_PREFIX: &str = "https://chatgpt.com/connector/oauth/";
/// Gemini's callbacks: the app's per-user one, followed by an id, and Gemini Enterprise's
const GEMINI_CALLBACK_PREFIX: &str = "https://oauth-redirect.googleusercontent.com/r/";
const GEMINI_ENTERPRISE_CALLBACK: &str = "https://vertexaisearch.cloud.google.com/oauth-redirect";

pub(super) struct Auth {
    password: Vec<u8>,
    key: [u8; 32],
    /// extra redirect addresses allowed (--redirect)
    redirects: Vec<String>,
    failures: Mutex<Vec<Instant>>,
}

/// What a sign-in endpoint answers: status, content type, extra headers, body
pub(super) struct Reply {
    pub status: u16,
    pub content_type: &'static str,
    pub headers: Vec<(&'static str, String)>,
    pub body: String,
}

impl Reply {
    fn json(status: u16, j: &Json) -> Reply {
        Reply {
            status,
            content_type: "application/json",
            headers: vec![("Cache-Control", "no-store".into())],
            body: j.dump(),
        }
    }

    fn error(status: u16, code: &str, description: &str) -> Reply {
        Reply::json(
            status,
            &Json::Obj(vec![
                ("error".into(), Json::Str(code.into())),
                ("error_description".into(), Json::Str(description.into())),
            ]),
        )
    }

    fn html(status: u16, body: String) -> Reply {
        Reply {
            status,
            content_type: "text/html; charset=utf-8",
            headers: vec![
                ("Cache-Control", "no-store".into()),
                ("X-Frame-Options", "DENY".into()),
                (
                    "Content-Security-Policy",
                    // no form-action: browsers apply it to the redirect back to the
                    // client after the password is sent, which blocks sign-in
                    "default-src 'none'; style-src 'unsafe-inline'; frame-ancestors 'none'".into(),
                ),
            ],
            body,
        }
    }

    fn redirect(to: String) -> Reply {
        Reply {
            status: 302,
            content_type: "text/plain; charset=utf-8",
            headers: vec![("Location", to), ("Cache-Control", "no-store".into())],
            body: String::new(),
        }
    }
}

fn now() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |d| d.as_secs())
}

fn obj(fields: Vec<(&str, Json)>) -> Json {
    Json::Obj(
        fields
            .into_iter()
            .map(|(k, v)| (k.to_string(), v))
            .collect(),
    )
}

fn s(t: &str) -> Json {
    Json::Str(t.to_string())
}

impl Auth {
    pub(super) fn new(password: &str, redirects: Vec<String>) -> Auth {
        let mut seed = b"galileo mcp signing key\0".to_vec();
        seed.extend_from_slice(password.as_bytes());
        Auth {
            password: password.as_bytes().to_vec(),
            key: sha256(&seed),
            redirects,
            failures: Mutex::new(vec![]),
        }
    }

    // ------------------------------------------------------------ signed values

    /// A signed, expiring value: base64url(json) "." base64url(hmac)
    fn sign(&self, kind: &str, secs: u64, fields: Vec<(&str, Json)>) -> String {
        let mut all = vec![("k", s(kind)), ("exp", Json::Num((now() + secs) as f64))];
        all.extend(fields);
        let payload = b64url(obj(all).dump().as_bytes());
        let mac = b64url(&hmac_sha256(&self.key, payload.as_bytes()));
        format!("{}.{}", payload, mac)
    }

    /// The fields of a signed value of this kind, if the signature holds and it has
    /// not expired
    fn verify(&self, kind: &str, token: &str) -> Option<Json> {
        let (payload, mac) = token.split_once('.')?;
        let want = b64url(&hmac_sha256(&self.key, payload.as_bytes()));
        if !same(want.as_bytes(), mac.as_bytes()) {
            return None;
        }
        let j = Json::parse(std::str::from_utf8(&unb64url(payload)?).ok()?).ok()?;
        if j.get("k").and_then(Json::as_str) != Some(kind) {
            return None;
        }
        let exp = j.get("exp").and_then(Json::as_f64)?;
        (exp >= now() as f64).then_some(j)
    }

    /// Does this Authorization header carry a valid access token?
    pub(super) fn allows(&self, authorization: Option<&str>) -> bool {
        authorization
            .and_then(|h| {
                let (scheme, tok) = h.trim().split_once(' ')?;
                scheme.eq_ignore_ascii_case("bearer").then(|| tok.trim())
            })
            .is_some_and(|t| self.verify("access", t).is_some())
    }

    fn redirect_ok(&self, uri: &str) -> bool {
        if KNOWN_CALLBACKS.contains(&uri) || self.redirects.iter().any(|r| r == uri) {
            return true;
        }
        let id_ok = |id: &str, extra: &[char]| {
            !id.is_empty()
                && id.chars().all(|c| {
                    c.is_ascii_alphanumeric() || c == '-' || c == '_' || extra.contains(&c)
                })
        };
        if let Some(id) = uri.strip_prefix(CHATGPT_CALLBACK_PREFIX) {
            return id_ok(id, &[]);
        }
        if let Some(id) = uri.strip_prefix(GEMINI_CALLBACK_PREFIX) {
            return id_ok(id, &['.']) && !id.contains("..");
        }
        // loopback, any port (RFC 8252): Claude Code, MCP Inspector
        let rest = uri.strip_prefix("http://").unwrap_or("");
        let host = rest.split(['/', '?', '#']).next().unwrap_or("");
        let name = host.rsplit_once(':').map_or(host, |(h, p)| {
            if p.chars().all(|c| c.is_ascii_digit()) {
                h
            } else {
                host
            }
        });
        matches!(name, "localhost" | "127.0.0.1" | "[::1]")
    }

    // ------------------------------------------------------------ endpoints

    /// /.well-known/oauth-protected-resource
    pub(super) fn resource_metadata(&self, base: &str) -> Reply {
        Reply::json(
            200,
            &obj(vec![
                ("resource", s(&format!("{}/mcp", base))),
                ("authorization_servers", Json::Arr(vec![s(base)])),
                ("bearer_methods_supported", Json::Arr(vec![s("header")])),
                ("scopes_supported", Json::Arr(vec![s(SCOPE)])),
                ("resource_name", s("Galileo")),
            ]),
        )
    }

    /// /.well-known/oauth-authorization-server
    pub(super) fn server_metadata(&self, base: &str) -> Reply {
        let list = |v: &[&str]| Json::Arr(v.iter().map(|x| s(x)).collect());
        Reply::json(
            200,
            &obj(vec![
                ("issuer", s(base)),
                ("authorization_endpoint", s(&format!("{}/authorize", base))),
                ("token_endpoint", s(&format!("{}/token", base))),
                ("registration_endpoint", s(&format!("{}/register", base))),
                ("response_types_supported", list(&["code"])),
                (
                    "grant_types_supported",
                    list(&["authorization_code", "refresh_token"]),
                ),
                ("code_challenge_methods_supported", list(&["S256"])),
                (
                    "token_endpoint_auth_methods_supported",
                    list(&["none", "client_secret_post", "client_secret_basic"]),
                ),
                ("scopes_supported", list(&[SCOPE])),
                (
                    "authorization_response_iss_parameter_supported",
                    Json::Bool(true),
                ),
            ]),
        )
    }

    /// The 401 that starts sign-in
    pub(super) fn challenge(&self, base: &str) -> (&'static str, String) {
        (
            "WWW-Authenticate",
            format!(
                "Bearer resource_metadata=\"{}/.well-known/oauth-protected-resource\", scope=\"{}\"",
                base, SCOPE
            ),
        )
    }

    /// POST /register (RFC 7591): a public client; its id carries its redirect addresses
    pub(super) fn register(&self, body: &str) -> Reply {
        let Ok(req) = Json::parse(body) else {
            return Reply::error(400, "invalid_client_metadata", "the body is not JSON");
        };
        let uris: Vec<String> = match req.get("redirect_uris") {
            Some(Json::Arr(v)) => v
                .iter()
                .filter_map(Json::as_str)
                .map(String::from)
                .collect(),
            _ => vec![],
        };
        if uris.is_empty() {
            return Reply::error(400, "invalid_redirect_uri", "redirect_uris is required");
        }
        if let Some(bad) = uris.iter().find(|u| !self.redirect_ok(u)) {
            return Reply::error(
                400,
                "invalid_redirect_uri",
                &format!(
                    "{} is not an allowed redirect address (see galileo mcp --redirect)",
                    bad
                ),
            );
        }
        let name = req
            .get("client_name")
            .and_then(Json::as_str)
            .unwrap_or("")
            .chars()
            .take(80)
            .collect::<String>();
        let uri_list = Json::Arr(uris.iter().map(|u| s(u)).collect());
        let id = self.sign(
            "client",
            100 * 365 * 24 * 3600,
            vec![("r", uri_list.clone()), ("n", s(&name))],
        );
        Reply::json(
            201,
            &obj(vec![
                ("client_id", s(&id)),
                ("client_id_issued_at", Json::Num(now() as f64)),
                ("client_name", s(&name)),
                ("redirect_uris", uri_list),
                ("token_endpoint_auth_method", s("none")),
                (
                    "grant_types",
                    Json::Arr(vec![s("authorization_code"), s("refresh_token")]),
                ),
                ("response_types", Json::Arr(vec![s("code")])),
                ("scope", s(SCOPE)),
            ]),
        )
    }

    /// Check an authorization request; Ok gives the client's name
    fn check_authorize(&self, q: &[(String, String)]) -> Result<String, String> {
        let get = |k: &str| param(q, k).unwrap_or("");
        let client = self
            .verify("client", get("client_id"))
            .ok_or("unknown client: add the connector again")?;
        let uri = get("redirect_uri");
        let confidential = client.get("s").and_then(Json::as_bool) == Some(true);
        let registered = confidential
            || match client.get("r") {
                Some(Json::Arr(v)) => v.iter().any(|u| u.as_str() == Some(uri)),
                _ => false,
            };
        if !registered || !self.redirect_ok(uri) {
            return Err("this redirect address was not registered".into());
        }
        if get("response_type") != "code" {
            return Err("only response_type=code is supported".into());
        }
        let pkce = !get("code_challenge").is_empty();
        if (pkce || !confidential) && (!pkce || get("code_challenge_method") != "S256") {
            return Err("a PKCE code_challenge with method S256 is required".into());
        }
        Ok(client
            .get("n")
            .and_then(Json::as_str)
            .unwrap_or("")
            .to_string())
    }

    /// GET /authorize: the password page
    pub(super) fn authorize_page(&self, query: &str) -> Reply {
        let q = parse_form(query);
        match self.check_authorize(&q) {
            Ok(name) => Reply::html(200, page(&q, &name, None)),
            Err(e) => Reply::html(400, message_page(&e)),
        }
    }

    /// POST /authorize: the password was typed
    pub(super) fn authorize_submit(&self, body: &str, base: &str) -> Reply {
        let q = parse_form(body);
        let name = match self.check_authorize(&q) {
            Ok(n) => n,
            Err(e) => return Reply::html(400, message_page(&e)),
        };
        if let Err((status, e)) = self.check_password(&q) {
            return Reply::html(status, page(&q, &name, Some(e)));
        }
        let get = |k: &str| param(&q, k).unwrap_or("").to_string();
        let uri = get("redirect_uri");
        let code = self.sign(
            "code",
            CODE_SECS,
            vec![
                ("c", s(&get("client_id"))),
                ("r", s(&uri)),
                ("p", s(&get("code_challenge"))),
            ],
        );
        let mut to = format!(
            "{}{}code={}",
            uri,
            if uri.contains('?') { '&' } else { '?' },
            pct(&code)
        );
        if let Some(st) = param(&q, "state") {
            to.push_str(&format!("&state={}", pct(st)));
        }
        // RFC 9207: the client checks it came from the server it asked
        to.push_str(&format!("&iss={}", pct(base)));
        eprintln!(
            "galileo mcp: signed in {}",
            if name.is_empty() { "a client" } else { &name }
        );
        Reply::redirect(to)
    }

    /// The typed password, slowed down and limited when wrong
    fn check_password(&self, q: &[(String, String)]) -> Result<(), (u16, &'static str)> {
        {
            let mut f = self.failures.lock().unwrap();
            f.retain(|t| t.elapsed() < Duration::from_secs(60));
            if f.len() >= MAX_FAILURES_PER_MINUTE {
                return Err((
                    429,
                    "Too many wrong passwords. Wait a minute and try again.",
                ));
            }
        }
        let typed = param(q, "password").unwrap_or("");
        if !same(typed.as_bytes(), &self.password) {
            self.failures.lock().unwrap().push(Instant::now());
            std::thread::sleep(Duration::from_secs(1));
            eprintln!("galileo mcp: wrong password at sign-in");
            return Err((401, "Wrong password."));
        }
        Ok(())
    }

    /// The secret of a confidential client
    fn client_secret(&self, client_id: &str) -> String {
        let mut data = b"client secret\0".to_vec();
        data.extend_from_slice(client_id.as_bytes());
        b64url(&hmac_sha256(&self.key, &data))
    }

    /// GET /client: the password page for a client ID and secret
    pub(super) fn client_page(&self) -> Reply {
        Reply::html(200, client_form(None))
    }

    /// POST /client: the password was typed; show a new client ID and secret
    pub(super) fn client_submit(&self, body: &str, base: &str) -> Reply {
        let q = parse_form(body);
        if let Err((status, e)) = self.check_password(&q) {
            return Reply::html(status, client_form(Some(e)));
        }
        let name: String = param(&q, "name")
            .unwrap_or("")
            .trim()
            .chars()
            .take(80)
            .collect();
        let id = self.sign(
            "client",
            100 * 365 * 24 * 3600,
            vec![("n", s(&name)), ("s", Json::Bool(true))],
        );
        let secret = self.client_secret(&id);
        eprintln!("galileo mcp: made a client id and secret");
        Reply::html(200, client_made(base, &id, &secret))
    }

    /// The client that a /token request names, checked: a confidential one must send
    /// its secret, in the form or as HTTP Basic
    fn token_client(
        &self,
        q: &[(String, String)],
        authorization: Option<&str>,
        client: &str,
    ) -> Result<(), Reply> {
        let basic = authorization
            .and_then(|h| {
                let (scheme, cred) = h.trim().split_once(' ')?;
                scheme.eq_ignore_ascii_case("basic").then(|| cred.trim())
            })
            .and_then(|c| {
                let url = c.trim_end_matches('=').replace('+', "-").replace('/', "_");
                String::from_utf8(unb64url(&url)?).ok()
            })
            .and_then(|c| c.split_once(':').map(|(i, s)| (unpct(i), unpct(s))));
        let (id, secret) = match &basic {
            Some((i, s)) => (i.as_str(), s.as_str()),
            None => (
                param(q, "client_id").unwrap_or(""),
                param(q, "client_secret").unwrap_or(""),
            ),
        };
        if !id.is_empty() && id != client {
            return Err(Reply::error(
                400,
                "invalid_grant",
                "the code belongs to another client",
            ));
        }
        let confidential = self
            .verify("client", client)
            .and_then(|c| c.get("s").and_then(Json::as_bool))
            == Some(true);
        if confidential && !same(secret.as_bytes(), self.client_secret(client).as_bytes()) {
            return Err(Reply::error(
                401,
                "invalid_client",
                "the client secret is wrong",
            ));
        }
        Ok(())
    }

    fn tokens(&self, client_id: &str) -> Reply {
        let access = self.sign("access", ACCESS_SECS, vec![("c", s(client_id))]);
        let refresh = self.sign("refresh", REFRESH_SECS, vec![("c", s(client_id))]);
        Reply::json(
            200,
            &obj(vec![
                ("access_token", s(&access)),
                ("token_type", s("Bearer")),
                ("expires_in", Json::Num(ACCESS_SECS as f64)),
                ("refresh_token", s(&refresh)),
                ("scope", s(SCOPE)),
            ]),
        )
    }

    /// POST /token (form-encoded): a code or a refresh token for new tokens
    pub(super) fn token(&self, body: &str, authorization: Option<&str>) -> Reply {
        let q = parse_form(body);
        let get = |k: &str| param(&q, k).unwrap_or("");
        match get("grant_type") {
            "authorization_code" => {
                let Some(code) = self.verify("code", get("code")) else {
                    return Reply::error(400, "invalid_grant", "the code is wrong or expired");
                };
                let field = |k: &str| code.get(k).and_then(Json::as_str).unwrap_or("").to_string();
                let client = field("c");
                if let Err(e) = self.token_client(&q, authorization, &client) {
                    return e;
                }
                if get("redirect_uri") != field("r") {
                    return Reply::error(400, "invalid_grant", "redirect_uri does not match");
                }
                // a confidential client may have left PKCE out
                let verifier = get("code_verifier");
                let pkce = !field("p").is_empty();
                if (pkce || !verifier.is_empty())
                    && (verifier.is_empty() || b64url(&sha256(verifier.as_bytes())) != field("p"))
                {
                    return Reply::error(
                        400,
                        "invalid_grant",
                        "the PKCE code_verifier does not match",
                    );
                }
                self.tokens(&client)
            }
            "refresh_token" => match self.verify("refresh", get("refresh_token")) {
                Some(r) => {
                    let client = r.get("c").and_then(Json::as_str).unwrap_or("").to_string();
                    if let Err(e) = self.token_client(&q, authorization, &client) {
                        return e;
                    }
                    self.tokens(&client)
                }
                None => Reply::error(
                    400,
                    "invalid_grant",
                    "the refresh token is wrong or expired",
                ),
            },
            "" => Reply::error(400, "invalid_request", "grant_type is missing"),
            _ => Reply::error(
                400,
                "unsupported_grant_type",
                "use authorization_code or refresh_token",
            ),
        }
    }
}

// ---------------------------------------------------------------- pages

fn esc(t: &str) -> String {
    t.replace('&', "&amp;")
        .replace('<', "&lt;")
        .replace('>', "&gt;")
        .replace('"', "&quot;")
        .replace('\'', "&#39;")
}

const STYLE: &str = "body{font:16px/1.5 system-ui,sans-serif;max-width:24rem;margin:4rem auto;padding:0 1rem;color:#222}\
h1{font-size:1.4rem}input[type=password]{width:100%;padding:.5rem;font-size:1rem;box-sizing:border-box}\
button{margin-top:1rem;padding:.5rem 1.2rem;font-size:1rem}.err{color:#b00}.small{color:#666;font-size:.9rem}";

fn page(q: &[(String, String)], client: &str, error: Option<&str>) -> String {
    let keep = [
        "response_type",
        "client_id",
        "redirect_uri",
        "code_challenge",
        "code_challenge_method",
        "state",
        "scope",
        "resource",
    ];
    let hidden: String = keep
        .iter()
        .filter_map(|k| param(q, k).map(|v| (k, v)))
        .map(|(k, v)| {
            format!(
                "<input type=\"hidden\" name=\"{}\" value=\"{}\">",
                k,
                esc(v)
            )
        })
        .collect();
    let uri = param(q, "redirect_uri").unwrap_or("");
    let host = uri
        .split("://")
        .nth(1)
        .and_then(|r| r.split(['/', '?']).next())
        .unwrap_or(uri);
    let who = if client.is_empty() {
        "An app".to_string()
    } else {
        esc(client)
    };
    format!(
        "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width\">\
<title>Sign in to Galileo</title><style>{}</style></head><body><h1>Sign in to Galileo</h1>\
<p>{} wants to run Galileo for you. You will be sent back to <b>{}</b>.</p>{}\
<form method=\"post\" action=\"authorize\">{}<label>Password<br><input type=\"password\" name=\"password\" autofocus autocomplete=\"current-password\"></label>\
<br><button type=\"submit\">Sign in</button></form></body></html>",
        STYLE,
        who,
        esc(host),
        error.map_or(String::new(), |e| format!(
            "<p class=\"err\">{}</p>",
            esc(e)
        )),
        hidden
    )
}

fn client_form(error: Option<&str>) -> String {
    format!(
        "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width\">\
<title>A client ID for Galileo</title><style>{}</style></head><body><h1>A client ID for Galileo</h1>\
<p>For an app that asks for an OAuth client ID and secret, such as Gemini. Apps that \
register themselves (Claude, ChatGPT) do not need one.</p>{}\
<form method=\"post\" action=\"/client\"><label>App name (optional)<br>\
<input name=\"name\" maxlength=\"80\" style=\"width:100%;padding:.5rem;font-size:1rem;box-sizing:border-box\"></label>\
<p><label>Password<br><input type=\"password\" name=\"password\" autofocus required></label></p>\
<button>Make a client ID</button></form></body></html>",
        STYLE,
        error.map_or(String::new(), |e| format!(
            "<p class=\"err\">{}</p>",
            esc(e)
        ))
    )
}

fn client_made(base: &str, id: &str, secret: &str) -> String {
    let row = |label: &str, value: &str| {
        format!(
            "<p>{}<br><input readonly value=\"{}\" onclick=\"this.select()\" \
style=\"width:100%;padding:.4rem;font:13px ui-monospace,monospace;box-sizing:border-box\"></p>",
            label,
            esc(value)
        )
    };
    format!(
        "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width\">\
<title>A client ID for Galileo</title><style>{}</style></head><body><h1>Your client ID</h1>\
<p>Copy these into the app. Changing the password cancels every client ID.</p>{}{}{}{}{}\
<p class=\"small\">Scopes: <code>{}</code>. Then type the password on the sign-in page the app opens.</p></body></html>",
        STYLE,
        row("MCP server URL", &format!("{}/mcp", base)),
        row("Client ID", id),
        row("Client secret", secret),
        row("Authorization URL", &format!("{}/authorize", base)),
        row("Token URL", &format!("{}/token", base)),
        SCOPE
    )
}

fn message_page(m: &str) -> String {
    format!(
        "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><title>Galileo sign-in</title><style>{}</style></head>\
<body><h1>Galileo sign-in</h1><p class=\"err\">{}</p></body></html>",
        STYLE,
        esc(m)
    )
}

// ---------------------------------------------------------------- encodings

/// key=value&... with %XX and + decoded
pub(super) fn parse_form(t: &str) -> Vec<(String, String)> {
    t.split('&')
        .filter(|p| !p.is_empty())
        .map(|p| {
            let (k, v) = p.split_once('=').unwrap_or((p, ""));
            (unpct(k), unpct(v))
        })
        .collect()
}

fn param<'a>(q: &'a [(String, String)], k: &str) -> Option<&'a str> {
    q.iter().find(|(a, _)| a == k).map(|(_, v)| v.as_str())
}

fn unpct(t: &str) -> String {
    let b = t.as_bytes();
    let mut out = Vec::with_capacity(b.len());
    let mut i = 0;
    while i < b.len() {
        match b[i] {
            b'+' => out.push(b' '),
            b'%' if i + 2 < b.len() => {
                match u8::from_str_radix(std::str::from_utf8(&b[i + 1..i + 3]).unwrap_or("x"), 16) {
                    Ok(v) => {
                        out.push(v);
                        i += 2;
                    }
                    Err(_) => out.push(b'%'),
                }
            }
            c => out.push(c),
        }
        i += 1;
    }
    String::from_utf8_lossy(&out).into_owned()
}

fn pct(t: &str) -> String {
    t.bytes()
        .map(|c| match c {
            b'A'..=b'Z' | b'a'..=b'z' | b'0'..=b'9' | b'-' | b'.' | b'_' | b'~' => {
                (c as char).to_string()
            }
            _ => format!("%{:02X}", c),
        })
        .collect()
}

const B64: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_";

/// base64url without padding
fn b64url(data: &[u8]) -> String {
    let mut out = String::with_capacity(data.len() * 4 / 3 + 4);
    for ch in data.chunks(3) {
        let n = (ch[0] as u32) << 16
            | (*ch.get(1).unwrap_or(&0) as u32) << 8
            | *ch.get(2).unwrap_or(&0) as u32;
        for i in 0..=ch.len() {
            out.push(B64[(n >> (18 - 6 * i) & 63) as usize] as char);
        }
    }
    out
}

fn unb64url(t: &str) -> Option<Vec<u8>> {
    let mut bits = 0u32;
    let mut nbits = 0;
    let mut out = vec![];
    for c in t.bytes() {
        let v = B64.iter().position(|&x| x == c)? as u32;
        bits = bits << 6 | v;
        nbits += 6;
        if nbits >= 8 {
            nbits -= 8;
            out.push((bits >> nbits) as u8);
            bits &= (1 << nbits) - 1;
        }
    }
    Some(out)
}

/// Compare without stopping at the first difference
fn same(a: &[u8], b: &[u8]) -> bool {
    let mut d = (a.len() != b.len()) as u8;
    for i in 0..a.len().max(b.len()) {
        d |= a.get(i).unwrap_or(&0) ^ b.get(i).unwrap_or(&0);
    }
    d == 0
}

// ---------------------------------------------------------------- SHA-256 and HMAC

const K: [u32; 64] = [
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
    0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
    0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2,
];

pub(super) fn sha256(data: &[u8]) -> [u8; 32] {
    let mut h: [u32; 8] = [
        0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab,
        0x5be0cd19,
    ];
    let mut msg = data.to_vec();
    msg.push(0x80);
    while msg.len() % 64 != 56 {
        msg.push(0);
    }
    msg.extend_from_slice(&((data.len() as u64) * 8).to_be_bytes());
    for block in msg.chunks(64) {
        let mut w = [0u32; 64];
        for i in 0..16 {
            w[i] = u32::from_be_bytes([
                block[4 * i],
                block[4 * i + 1],
                block[4 * i + 2],
                block[4 * i + 3],
            ]);
        }
        for i in 16..64 {
            let s0 = w[i - 15].rotate_right(7) ^ w[i - 15].rotate_right(18) ^ (w[i - 15] >> 3);
            let s1 = w[i - 2].rotate_right(17) ^ w[i - 2].rotate_right(19) ^ (w[i - 2] >> 10);
            w[i] = w[i - 16]
                .wrapping_add(s0)
                .wrapping_add(w[i - 7])
                .wrapping_add(s1);
        }
        let mut v = h;
        for i in 0..64 {
            let s1 = v[4].rotate_right(6) ^ v[4].rotate_right(11) ^ v[4].rotate_right(25);
            let ch = (v[4] & v[5]) ^ (!v[4] & v[6]);
            let t1 = v[7]
                .wrapping_add(s1)
                .wrapping_add(ch)
                .wrapping_add(K[i])
                .wrapping_add(w[i]);
            let s0 = v[0].rotate_right(2) ^ v[0].rotate_right(13) ^ v[0].rotate_right(22);
            let maj = (v[0] & v[1]) ^ (v[0] & v[2]) ^ (v[1] & v[2]);
            let t2 = s0.wrapping_add(maj);
            v = [
                t1.wrapping_add(t2),
                v[0],
                v[1],
                v[2],
                v[3].wrapping_add(t1),
                v[4],
                v[5],
                v[6],
            ];
        }
        for i in 0..8 {
            h[i] = h[i].wrapping_add(v[i]);
        }
    }
    let mut out = [0u8; 32];
    for i in 0..8 {
        out[4 * i..4 * i + 4].copy_from_slice(&h[i].to_be_bytes());
    }
    out
}

fn hmac_sha256(key: &[u8], data: &[u8]) -> [u8; 32] {
    let mut k = [0u8; 64];
    if key.len() > 64 {
        k[..32].copy_from_slice(&sha256(key));
    } else {
        k[..key.len()].copy_from_slice(key);
    }
    let mut inner: Vec<u8> = k.iter().map(|b| b ^ 0x36).collect();
    inner.extend_from_slice(data);
    let mut outer: Vec<u8> = k.iter().map(|b| b ^ 0x5c).collect();
    outer.extend_from_slice(&sha256(&inner));
    sha256(&outer)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn hex(b: &[u8]) -> String {
        b.iter().map(|x| format!("{:02x}", x)).collect()
    }

    #[test]
    fn sha256_and_hmac_vectors() {
        assert_eq!(
            hex(&sha256(b"")),
            "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
        );
        assert_eq!(
            hex(&sha256(
                b"abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"
            )),
            "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
        );
        // RFC 4231 test case 2
        assert_eq!(
            hex(&hmac_sha256(b"Jefe", b"what do ya want for nothing?")),
            "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
        );
        // RFC 7636 appendix B: PKCE S256
        assert_eq!(
            b64url(&sha256(b"dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk")),
            "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"
        );
        for n in 0..10 {
            let d: Vec<u8> = (0..n).map(|i| (i * 37) as u8).collect();
            assert_eq!(unb64url(&b64url(&d)).unwrap(), d);
        }
    }

    #[test]
    fn forms_and_redirects() {
        let q = parse_form("a=1+2&b=%2Fx%3F&c");
        assert_eq!(param(&q, "a"), Some("1 2"));
        assert_eq!(param(&q, "b"), Some("/x?"));
        assert_eq!(param(&q, "c"), Some(""));
        assert_eq!(unpct("100%"), "100%");
        let a = Auth::new("pw", vec![]);
        assert!(a.redirect_ok("https://claude.ai/api/mcp/auth_callback"));
        assert!(a.redirect_ok("http://localhost:3118/callback"));
        assert!(a.redirect_ok("http://127.0.0.1/callback"));
        assert!(!a.redirect_ok("http://localhost.evil.com/callback"));
        assert!(!a.redirect_ok("https://evil.com/api/mcp/auth_callback"));
        assert!(a.redirect_ok("https://chatgpt.com/connector_platform_oauth_redirect"));
        assert!(a.redirect_ok("https://chatgpt.com/connector/oauth/abc-123_X"));
        assert!(!a.redirect_ok("https://chatgpt.com/connector/oauth/"));
        assert!(!a.redirect_ok("https://chatgpt.com/connector/oauth/a/../../x"));
        assert!(!a.redirect_ok("https://chatgpt.com/connector/oauth/a?next=evil"));
        assert!(!a.redirect_ok("https://chatgpt.com.evil.com/connector_platform_oauth_redirect"));
        assert!(a.redirect_ok(
            "https://oauth-redirect.googleusercontent.com/r/user_bound_custom-mcp-1-galileo_x.y"
        ));
        assert!(a.redirect_ok("https://vertexaisearch.cloud.google.com/oauth-redirect"));
        assert!(!a.redirect_ok("https://oauth-redirect.googleusercontent.com/r/"));
        assert!(!a.redirect_ok("https://oauth-redirect.googleusercontent.com/r/a/../x"));
        assert!(!a.redirect_ok("https://oauth-redirect.googleusercontent.com/r/a..b"));
    }

    #[test]
    fn sign_in_page_can_redirect_back() {
        // a form-action rule would stop the browser following the 302 to Claude
        let r = Reply::html(200, String::new());
        assert!(r.headers.iter().all(|(_, v)| !v.contains("form-action")));
    }

    #[test]
    fn tokens_are_signed_and_expire() {
        let a = Auth::new("pw", vec![]);
        let t = a.sign("access", 60, vec![]);
        assert!(a.allows(Some(&format!("Bearer {}", t))));
        assert!(!a.allows(Some(&format!("Bearer {}x", t))));
        assert!(a.verify("refresh", &t).is_none());
        assert!(!Auth::new("other", vec![]).allows(Some(&format!("Bearer {}", t))));
        let old = a.sign("access", 0, vec![]);
        std::thread::sleep(Duration::from_millis(1100));
        assert!(!a.allows(Some(&format!("Bearer {}", old))));
    }
}
