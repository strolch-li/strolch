# Strolch OIDC web integration

`strolch-oidc-web` is an optional JAX-RS browser adapter over `strolch-oidc`. It provides reusable authorization-code
login endpoints and a separate, opt-in self-service identity-linking resource. It does not select application roles or
issue application sessions. Applications explicitly register `OidcWebResource` with an `OidcWebApplication` policy
hook, and register `OidcWebLinkResource` separately with an `OidcWebLinkApplication` hook. Missing hooks are not
allowed, and the module itself has no role-grant defaults.

## Browser and server flow

1. The browser sends a same-origin `POST /strolch/oidc/login`. The resource checks the request `Origin` against the fixed
   callback origin and rejects cross-site `Sec-Fetch-Site` and `Authorization` headers. The application hook must also
   validate its own CSRF token and revoke any old application session before allowing login to continue.
2. The resource creates an authorization-code + PKCE transaction with `StrolchOidcClient`, stores it in a bounded
   process-local map, and returns JSON containing an `authorizationUri`. A separate random browser-binding value is
   sent as a Secure/HttpOnly/SameSite=Lax cookie; only its hash is stored.
3. The browser navigates to the returned URI. The provider redirects to the configured callback, which must be the
   mounted resource's fixed `/strolch/oidc/callback` URL. The callback is a top-level GET and is bound by the Lax cookie, exact
   single state, and the one-use transaction; duplicate or replayed callbacks fail closed.
4. The resource exchanges the code and calls the application hook only with `VerifiedOidcIdentity`. The hook returns an
   authorized, pending, denied, or failed result. The generic resource issues no application cookie itself; it only
   carries the single application session cookie returned for an authorized result. The redirect is selected from the
   fixed same-origin URLs in configuration, never from callback parameters.

The protocol client also validates PKCE, issuer, signature/algorithm, audience/authorized party, expiry and nonce. The
browser adapter rejects ambiguous `state`, `code` and provider-error parameters and clears the transaction cookie on
every callback outcome. OAuth error details, callback values and exception messages are not emitted in framework logs.

## Registering the resource

Add `li.strolch:strolch-oidc-web` to the application, create one `StrolchOidcClient` and `StrolchOidcWebClient` per
configured provider, and register one long-lived `OidcWebResource` instance with the application's Jersey
`ResourceConfig`:

```java
StrolchOidcClient protocolClient = new StrolchOidcClient(clientConfiguration);
StrolchOidcWebClient webClient = new StrolchOidcWebClient(protocolClient);
OidcWebConfiguration webConfiguration = new OidcWebConfiguration(
        redirectUri,
        applicationOrigin.resolve("/"),
        applicationOrigin.resolve("/#sso-pending"),
        applicationOrigin.resolve("/#sso-denied"),
        applicationOrigin.resolve("/#sso-failed"),
        allowHttpLoopbackForDevelopment);
resourceConfig.register(new OidcWebResource(webConfiguration, () -> webClient, applicationPolicy));
```

`redirectUri` must be the registered fixed URI ending in `/strolch/oidc/callback`; the JAX-RS resource path keeps the
shared framework endpoint namespace separate from application APIs. Mount the resource under an application base path
so that this URL reaches the callback method. The success, pending, denied and failed destinations must be
query-free URLs on the callback's origin. Production callbacks require HTTPS and the transaction cookie's Secure
attribute. Plain HTTP is accepted only when loopback development is explicitly enabled, and then the cookie is
non-Secure; never expose this exception to a network.

Implement both `OidcWebApplication` methods:

- `validateLoginRequest(HttpServletRequest, HttpHeaders)` must enforce the app's same-origin CSRF mechanism and revoke
  any existing app session at initiation. Do not rely on the callback receiving an existing Strict cookie: a genuinely
  cross-site callback omits it.
- `authenticate(VerifiedOidcIdentity, HttpServletRequest)` must link the exact verified `(issuer, subject)` safely,
  apply an explicit least-privilege policy, and return `pending()`/`denied()` when access is not granted. Return
  `authorized(sessionCookie)` only after the application's normal session checks and issuance succeed. Do not use email,
  preferred username, or an arbitrary provider group as identity proof or implicit privilege input.

The standard Strolch REST authentication filter allows the login route and callback plus only the link callback without
an application session. The link start, pending, confirm, bindings, and unlink routes remain authenticated. Mounting
these resources in a different REST stack requires the same narrow callback exemption while keeping application
authorization and CSRF validation in the hooks.

## Self-service identity linking

`OidcWebLinkResource` is a separate, opt-in resource. It does not change `OidcWebResource` login semantics and does not
revoke the local session at initiation. Register one long-lived link resource only when the application provides an
`OidcWebLinkApplication`, a fixed callback/configuration, and a server-side allowlist of provider IDs. For each provider,
create a dedicated OIDC client whose configured redirect URI is the fixed link callback, for example
`https://app.example.org/strolch/oidc/link/callback`; do not reuse the login client's callback configuration.

```java
URI linkCallback = URI.create("https://app.example.org/strolch/oidc/link/callback");
var linkProtocol = new StrolchOidcClient(OidcClientConfiguration.withDefaults(
        issuer, clientId, clientSecret, linkCallback, false));
var linkWebClient = new StrolchOidcWebClient(linkProtocol);
var linkConfiguration = new OidcWebLinkConfiguration(
        linkCallback, URI.create("https://app.example.org/account/link"), false);
resourceConfig.register(new OidcWebLinkResource(
        linkConfiguration, Map.of("corporate", () -> linkWebClient), linkingApplication));
```

The provider identifier is selected by the browser from the application's UI, but it is resolved only through the
server-created map. The browser cannot supply an issuer, discovery URL, redirect URI, client secret, or arbitrary
provider. The map key must match `[A-Za-z0-9._-]{1,64}`. The callback and confirmation redirect are fixed at
configuration time, same-origin, query-free URIs; production uses HTTPS and Secure cookies.

The resource contract is:

| Endpoint | Contract |
| --- | --- |
| `POST /strolch/oidc/link/start` | Same-origin JSON `{ "providerId": "corporate", "password": "..." }`. The application hook validates CSRF, confirms the current certificate belongs to an enabled local account, and performs fresh local-password verification. The resource returns `{ "authorizationUri": "..." }` and sets a per-flow HttpOnly `SameSite=Lax` browser-binding cookie. |
| `GET /strolch/oidc/link/callback?code=...&state=...` | Fixed provider callback; it does not require the application session cookie. The resource validates unique callback parameters and the one-use transaction/cookie binding, exchanges the code, and stages the verified identity server-side. It redirects only to the configured confirmation page and clears the transaction cookie. |
| `GET /strolch/oidc/link/pending` | Authenticated application session. Returns pending `stageId`, `providerId`, and expiry values for the same initiating user/session only; `stageId` is a UI reference, not proof. |
| `POST /strolch/oidc/link/confirm` | Same-origin JSON `{ "stageId": "...", "confirm": true }`, with CSRF validation in the application hook and the per-stage HttpOnly `SameSite=Strict` cookie. The application must confirm the same stable user ID and session ID that initiated the flow before committing. |
| `GET /strolch/oidc/link/bindings` | Authenticated list of exact issuer/subject pairs for the current local account only. Responses are `no-store`. |
| `POST /strolch/oidc/link/unlink` | Same-origin JSON `{ "issuer": "...", "subject": "...", "password": "..." }`. The application reauthenticates the local account and unlinks only that exact pair. |

The hook must implement `beginLink`, `currentLinkSession`, `confirmLink`, `listLinkedIdentities`, and `unlinkIdentity`.
`beginLink` returns a server-derived `OidcWebLinkSession` containing the stable Strolch user ID, certificate session ID,
and expiry; never accept those values from the browser. At confirmation, revalidate CSRF, the exact active certificate,
local account state, session ID, and expiry, then pass the staged `VerifiedOidcIdentity` to the Strolch privilege
handler. The browser never supplies provider identity as proof. Use the core `reauthenticateLocalAccount`,
`linkLocalIdentity`, `getLocalIdentityBindings`, and `unlinkLocalIdentity` operations; do not directly update users or
REMOTE identity role mappings.

Link and unlink increment the local account authorization version and invalidate every session, including the current
one; the user must sign in again. An unlinked exact pair remains reserved against automatic REMOTE provisioning until a
privileged, audited recovery releases it. Linking the same pair back to its original owner still requires fresh local
proof and provider verification. See [`ExternalIdentityPersistence.md`](../strolch-privilege/docs/ExternalIdentityPersistence.md)
for migration, tombstones, storage atomicity, audit limits, and recovery guidance.

## Operational and logging limits

Login transactions are held in memory in the login resource instance, expire no later than their protocol transaction,
and are bounded by its configured capacity. Link transactions and staged identities use a separate in-memory store,
with a five-minute default lifetime and 256 total pending/staged entries (configurable to at most 2,048). All are lost
on restart and are not shared across instances. Do not register either resource on multiple nodes or behind
nondeterministic load balancing until a shared store with atomic single-use consumption is implemented; sticky routing
does not survive restart or failover.

Strolch REST diagnostics and audit records omit query parameters, redact credential-like headers, and never print
cookie values. This does not control ingress, reverse-proxy, CDN, browser-history, or identity-provider logs. Configure
those systems to avoid recording callback query strings and credentials, and use HTTPS end-to-end in production.
Applications must also avoid reflecting raw provider errors or callback values into pages, audit messages, or logs.