# Strolch OIDC module

`strolch-oidc` implements the reusable OIDC authorization-code + PKCE S256 protocol boundary. It performs discovery,
code exchange, asymmetric ID-token signature verification, and issuer, audience, `azp`, expiry, `iat`, `nbf`, and nonce
validation. It returns a `VerifiedOidcIdentity` containing the exact verified issuer and subject plus an immutable view
of signed claims; it does not provision Strolch users, map groups, or grant roles.

Configure an ordered list of OAuth scope tokens with `OidcClientConfiguration`; `openid` is required and is the default
when using an existing constructor or `withDefaults`. The list accepts up to 32 valid RFC 6749 tokens, each no longer
than 256 characters. Applications may request additional scopes such as `profile` or `groups`, but authorization-code
token requests do not repeat the requested scope and this module does not fetch UserInfo. Any claims used for identity or
role policy must still come from the verified ID token and be explicitly selected by the application.

## Integrating a web application

For reusable JAX-RS login and callback endpoints over this protocol client, use the optional
[`strolch-oidc-web` module](../strolch-oidc-web/README.md). It also provides an opt-in explicit linking ceremony when
used with the supported Strolch privilege persistence handlers. Applications still provide the server-side session,
CSRF, provider allowlist, and application authorization hooks.

This module is the protocol-verification library, not an HTTP server or a complete login system. Applications can use
`strolch-oidc-web` for the shared JAX-RS initiation/callback flow, or implement their own browser endpoints and
transaction storage. Application session management and CSRF remain application responsibilities. When linking is
enabled, Strolch privilege owns the exact-pair binding, authorization-version revocation, and persistence semantics;
application code must not infer ownership from username, email, or other claims. The paths in the direct-integration
examples below are chosen by the application; the protocol library does not register them.

### Linked identity boundary

`VerifiedOidcIdentity` is produced only after authorization-code exchange and ID-token validation. Its exact `(issuer,
subject)` pair is the only provider identity key suitable for linking. A local account may own multiple pairs, but a
pair already assigned to a local or REMOTE account is a collision; applications must not merge accounts or fall back
to automatic REMOTE provisioning after a local unlink. Linked authentication uses the local account's current state
and Strolch privileges, not provider-mapped grants.

For browser-based self-service linking, register the opt-in `OidcWebLinkResource` from `strolch-oidc-web`, configure a
fixed provider allowlist and callback, and implement its `OidcWebLinkApplication` hooks. The hooks must bind the flow to
the authenticated local user and stable session ID, validate same-origin/CSRF policy, require fresh local-password proof
at initiation and unlink, and require explicit same-session confirmation after the provider callback. See the
[`strolch-oidc-web` linking contract](../strolch-oidc-web/README.md#self-service-identity-linking) and the
[`ExternalIdentityPersistence` guide](../strolch-privilege/docs/ExternalIdentityPersistence.md) for storage, migration,
revocation, recovery, audit, and single-writer constraints.

### Pocket ID setup

For example, the application is at `https://app.example.org`, and Pocket ID is at `https://id.example.org`.

1. In Pocket ID, create an OIDC client and register the exact callback URI
   `https://app.example.org/oidc/callback`. Enable PKCE for the client and select a supported signing algorithm, such
   as `RS256`. Save the generated client ID and, for a confidential client, its secret in protected server-side
   configuration. A public client uses no secret and requires the provider's metadata to advertise `none` as a token
   endpoint authentication method.
2. Configure the application with the exact **issuer** from Pocket ID's discovery document (for this example,
   `https://id.example.org`), not the discovery URL itself. Both the browser and the application server must reach the
   appropriate HTTPS endpoints and the server's JVM must trust their certificates. Do not derive the callback URI from
   request headers; configure it once and register the same value with Pocket ID.
3. If the application explicitly maps Pocket ID groups, request `openid profile groups` and read the `groups` string
   array from the verified ID token. A missing, malformed or unconsented claim must not grant a role. Group membership
   must be controlled by trusted administrators; start with no automatic privileged mappings.

Pocket ID's `INTERNAL_APP_URL` can make discovery advertise internal token and JWKS URLs. They must be reachable and use
trusted HTTPS; a Docker hostname with plain HTTP is rejected. HTTP is allowed only for explicitly enabled loopback
development, not for general container or private-network addresses. Consult [Pocket ID's documentation](https://pocket-id.org/docs)
for its current client configuration options.

### Requests and responsibilities

The provider's discovery metadata supplies the actual authorization, token and JWKS URLs; do not hard-code Pocket ID
endpoint paths. The following illustrates a confidential client and the standard top-level GET callback:

| Caller → recipient | Request | Responsibility |
| --- | --- | --- |
| Application server → Pocket ID | `GET https://id.example.org/.well-known/openid-configuration` | `new StrolchOidcClient(configuration)` discovers and validates metadata. |
| Browser → application | `POST /oidc/login` | Application checks same-origin and CSRF, revokes any old session, starts and stores a transaction, and responds with its authorization URI. |
| Browser → discovered authorization endpoint | Top-level `GET` redirect | The browser navigates to `transaction.authorizationUri()`; Pocket ID authenticates the user and, if applicable, asks for consent. |
| Pocket ID → browser → application | Top-level `GET /oidc/callback?code=...&state=...` or `?error=...&state=...` | Application checks the browser binding and callback parameters, atomically takes the transaction, and handles provider errors. |
| Application server → discovered token endpoint | `POST` authorization-code exchange | `exchangeAuthorizationResponse` sends the code, fixed redirect URI and PKCE verifier; a confidential client uses `client_secret_basic`. |
| Application server → discovered JWKS endpoint | `GET` signing keys | The module verifies the ID token and returns a verified identity; it does not return an application session. |
| Application → browser | `303` to a fixed local success, pending or error page | Application authorizes the identity, issues a local session only when permitted, clears the transaction cookie and removes the callback query from the address bar. |

An HTML form can submit the protected `POST` and receive a redirect to the authorization URI. Alternatively, an
application may return the URI in a same-origin JSON response and have JavaScript perform a top-level navigation; a
background `fetch` of the provider URL is not the browser sign-in flow. The precise response format is app-specific.
The generated authorization URI contains `response_type=code`, `client_id`, `redirect_uri`, `scope`, `state`, `nonce`,
`code_challenge` and `code_challenge_method=S256`; use the returned URI as-is rather than assembling it yourself.

For example, if the application chooses the JSON variant, its login page can use the following. The server must issue
`csrfToken` to that browser's pre-authentication session, verify it and the exact `Origin` on the `POST`, reject
cross-origin use, and respond with JSON `{ "authorizationUri": "..." }` and the transaction cookie:

```javascript
const response = await fetch('/oidc/login', {
    method: 'POST',
    credentials: 'same-origin',
    headers: {'X-CSRF-Token': csrfToken}
});
if (!response.ok) throw new Error('Unable to start sign-in');
const {authorizationUri} = await response.json();
window.location.assign(authorizationUri);
```

### Configure the client

Add the module using the Strolch version compatible with the rest of the application:

```xml
<dependency>
    <groupId>li.strolch</groupId>
    <artifactId>strolch-oidc</artifactId>
    <version>2.9.0-SNAPSHOT</version>
</dependency>
```

For example, create a client on the server using values from protected configuration, not browser input:

```java
import java.net.URI;
import java.util.List;
import li.strolch.oidc.OidcClientConfiguration;
import li.strolch.oidc.StrolchOidcClient;

var configuration = OidcClientConfiguration.withDefaults(
        URI.create("https://id.example.org"),
        clientId,                         // Pocket ID client ID from server configuration
        clientSecret,                     // server secret; null for a public client
        URI.create("https://app.example.org/oidc/callback"),
        false,                            // never allow HTTP in production
        List.of("openid", "profile", "groups"));
var oidcClient = new StrolchOidcClient(configuration); // performs network discovery; may throw OidcException
```

The `clientId` and `clientSecret` variables represent securely loaded application configuration. The default accepted
ID-token signing algorithms are `RS256`, `PS256`, `ES256` and `EdDSA`; the constructor overloads permit other supported
asymmetric algorithms to be explicitly selected. ML-DSA is not supported. Discovery fails if the provider does not
advertise a configured algorithm, code flow, PKCE S256 or the required client authentication method. `withDefaults`
uses a five-minute transaction lifetime and 60 seconds of clock skew; overloads allow other bounded values.

### Implement the endpoints

The following is framework-neutral pseudocode. Transaction storage, cookie operations, request parsing, session
handling and responses are application responsibilities, not Strolch APIs.

1. **`POST /oidc/login`:** Require a same-origin CSRF-protected request. Revoke the current local session now, even if
   sign-in is later cancelled: a cross-site callback may not carry a `SameSite=Strict` session cookie. Call:

   ```java
   OidcAuthorizationTransaction transaction = oidcClient.beginAuthorization();
   URI authorizationUri = transaction.authorizationUri();
   ```

   Generate a separate cryptographically random browser-binding value. Store the original `transaction` server-side,
   associated with that value and its `transaction.state()`, until `transaction.expiresAt()`; limit the number of
   pending transactions and purge expired entries. Put only the binding value in a short-lived `Secure`, `HttpOnly`,
   `SameSite=Lax` cookie scoped to the callback path. Return or redirect to `authorizationUri` for top-level browser
   navigation. Do not put the transaction, nonce or verifier in a cookie, browser storage or logs.

2. **`GET /oidc/callback`:** Parse the query with duplicate detection; require exactly one nonempty `state` and exactly
   one nonempty `code` **or** `error`, never both. Reject duplicate or malformed values, and missing or duplicate
   binding cookies. Atomically find **and remove** the unexpired transaction only when both the cookie and
   returned state match; reject unknown, mismatched and replayed callbacks. Do not remove a newer transaction merely
   because an older tab returned with a stale state. Provider errors still require a matching transaction and consume
   it, but must not be sent to the exchange method. Clear the matching binding cookie and show a generic failure on
   cancellation or error; never render or log the provider's raw error details.

3. For a valid callback containing exactly one code and state, exchange using the **same original server-side object**:

   ```java
   VerifiedOidcIdentity identity = oidcClient.exchangeAuthorizationResponse(transaction, state, code);
   String issuer = identity.issuer();
   String subject = identity.subject();
   List<String> groups = identity.stringListClaim("groups").orElse(List.of());
   ```

   Import the types from `li.strolch.oidc`. Catch `OidcException` and fail without creating a session; network,
   provider, token or validation failures require a new login. The library checks state, expiration and single use too,
   but its object-level replay protection does not replace the browser-bound atomic store. Transactions are not publicly
   reconstructible or serializable; design routing and restart behavior accordingly. For multiple processes, ensure
   requests reach the process retaining the original object and use an atomic replay strategy; process restart loses
   outstanding transactions and users must begin again.

4. **Authorize, then create a session:** Identify the user only by the exact verified `(issuer, subject)` pair, never by
   name or email. Apply an explicit local access policy: an unknown or unapproved identity may be recorded as pending,
   but gets no normal session. Blocked users and users without required application privileges must be denied. Map
   trusted groups only through an explicit allowlist, and never grant administrative privileges merely because OIDC is
   enabled. On success, rotate the local session and issue a new `Secure`, `HttpOnly`, appropriately `SameSite` cookie;
   protect subsequent application endpoints with local authorization. A local logout revokes the local session, not
   necessarily the Pocket ID session.

For applications using Strolch privileges, use `PrivilegeHandler.registerExternalIdentity` to create or resolve a
pending `REMOTE` user, then `StrolchSessionHandler.authenticateExternalIdentity(userId, mappedRoles, source)` after
applying the application's policy. `ExternalIdentityPendingException` means no certificate was issued. Check the
resulting certificate for the application's required privilege, invalidating it if that check fails. The application
must provide the collision-safe candidate and enable a supported external-identity store. For example, with
`privilegeHandler` and `sessionHandler` supplied by the application's initialized Strolch runtime:

```java
// Generate a unique local username on the server; never use a provider name or email as account proof.
String localName = "oidc-" + UUID.randomUUID();
var binding = new ExternalIdentity(issuer, subject, false, null);
var candidate = new User(null, localName, null, "External identity", "", UserState.REMOTE,
        Set.of(), Set.of(), Locale.ROOT, Map.of(), false, UserHistory.EMPTY, binding, 0);
User registered = privilegeHandler.registerExternalIdentity(candidate);

// No automatic grants: raises ExternalIdentityPendingException until an administrator assigns roles.
Certificate certificate = sessionHandler.authenticateExternalIdentity(registered.getUserId(), Set.of(), "app-oidc");
// Check the application's required privileges before issuing a cookie; invalidate certificate if denied.
```

The imports for this fragment are `java.util.*`, `li.strolch.privilege.model.*` and
`li.strolch.privilege.model.internal.*`. A candidate has no local password, groups, roles or pre-populated mapping.
Registration resolves an existing exact binding without renaming it; reject
collisions rather than linking accounts. If automatic group mapping is enabled, replace the empty mapped-role set only
with the result of the application's explicit policy, not raw provider group names. See
[External identity persistence](../strolch-privilege/docs/ExternalIdentityPersistence.md) for access controls,
revocation and storage requirements. Do not use the generic SSO reconciliation as an implicit identity linker.

### Operational checks

- Return fixed local redirects with `Cache-Control: no-store` and `Referrer-Policy: no-referrer`. Redact callback query
  strings, authorization URI/response values, authorization codes, state, cookies, PKCE material, tokens and secrets
  from application, proxy, access and error logs. Avoid third-party resources on the callback response and never use a
  request-provided redirect target.
- Protect configured issuer and egress destinations: discovered HTTPS endpoints need not share the issuer's hostname,
  and this module does not enforce an outbound host allowlist. Do not accept an arbitrary issuer from a browser.
- Test cancellation, duplicate and replayed callbacks, wrong browser/state, expiry, provider outages, key rotation,
  pending and blocked users, session revocation, and a real cross-site browser redirect. Changes at the IdP are observed
  when the application next learns of them; define session expiry and local revocation accordingly.

## Browser adapter contract

Create one `StrolchOidcClient` for a fixed provider configuration and redirect URI. Call `beginAuthorization()` and
retain the returned `OidcAuthorizationTransaction` server-side. The adapter must keep transaction storage short-lived,
bounded, single-use, and bound to the initiating browser; it must atomically consume the server-side entry before
calling `exchangeAuthorizationResponse(transaction, callbackState, authorizationCode)`. Never reconstruct a
transaction from browser-supplied state, nonce, or PKCE values. The transaction object includes secret PKCE material and
must not be serialized into browser-visible state or logged.

The protocol transaction enforces its configured expiration and can be consumed once. The adapter remains responsible
for CSRF-protected same-origin initiation, a separate browser-binding cookie suitable for the top-level provider
callback, fixed clean local redirects, session rotation, and redacting codes/tokens/cookies from logs. A local Strolch
logout does not imply logout at the identity provider.

## Provider trust

Production issuer, authorization, token, JWKS, and redirect endpoints must use HTTPS. HTTP is accepted only when the
operator explicitly enables loopback development mode and the endpoint host is `localhost` or a numeric loopback
address. Discovery and JWKS requests use a no-redirect HTTP client; token requests explicitly disable redirects, so an
HTTPS endpoint cannot silently redirect protocol data to HTTP. TLS certificate and hostname checks use the JDK defaults.

The configured signing-algorithm set must be a non-empty subset of the supported asymmetric algorithms. The effective
set is additionally intersected with the provider's advertised ID-token signing algorithms. JWKS are retrieved for each
verification, so rotated signing keys take effect without restarting the client. Client secrets are sent only through
Nimbus `client_secret_basic` authentication to the validated token endpoint; public clients use the OAuth `client_id`
form and PKCE.

Provider attributes such as username, email, and group claims are signed data, not account-link proof or local role
assignments. Integrators must identify accounts by exact `(issuer, subject)`, use only explicitly selected claims, and
apply a separate least-privilege policy. Do not copy AGPL-3.0-only PR code into this Apache-2.0 Strolch module.