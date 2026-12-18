# Strolch OIDC web integration

`strolch-oidc-web` is an optional JAX-RS browser adapter over `strolch-oidc`. It provides reusable authorization-code
login and callback endpoints; it does not select application roles, link accounts, or issue application sessions.
Applications explicitly register `OidcWebResource` and provide an `OidcWebApplication` policy hook. A missing hook is
not allowed, and the module itself has no role-grant defaults.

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

This module includes routes in the standard Strolch REST authentication filter's unauthenticated route list. Mounting it
in a different REST stack requires equivalent unauthenticated access to the initiation and callback endpoints while
keeping application authorization in the hook.

## Operational and logging limits

Transactions are held in memory in the resource instance, expire no later than their protocol transaction, and are
bounded by the configured capacity (default 1,024). They are lost on restart and are not shared across instances. Do
not run this resource on multiple nodes or behind nondeterministic load balancing until a shared store with atomic
single-use consumption is implemented; sticky routing does not survive restart or failover.

Strolch REST diagnostics and audit records omit query parameters, redact credential-like headers, and never print
cookie values. This does not control ingress, reverse-proxy, CDN, browser-history, or identity-provider logs. Configure
those systems to avoid recording callback query strings and credentials, and use HTTPS end-to-end in production.
Applications must also avoid reflecting raw provider errors or callback values into pages, audit messages, or logs.