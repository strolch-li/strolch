/*
 * Copyright (c) 2013-2026 Robert von Burg <eitch@eitchnet.ch>
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package li.strolch.oidc;

import com.nimbusds.jose.JWSAlgorithm;
import com.nimbusds.jose.JWSHeader;
import com.nimbusds.jose.crypto.RSASSASigner;
import com.nimbusds.jose.jwk.JWKSet;
import com.nimbusds.jose.jwk.RSAKey;
import com.nimbusds.jwt.JWTClaimsSet;
import com.nimbusds.jwt.SignedJWT;
import com.nimbusds.oauth2.sdk.pkce.CodeChallenge;
import com.nimbusds.oauth2.sdk.pkce.CodeChallengeMethod;
import com.nimbusds.oauth2.sdk.pkce.CodeVerifier;
import com.sun.net.httpserver.HttpExchange;
import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.net.ServerSocket;
import java.net.URI;
import java.net.URLDecoder;
import java.nio.charset.StandardCharsets;
import java.security.KeyPair;
import java.security.KeyPairGenerator;
import java.security.interfaces.RSAPrivateKey;
import java.security.interfaces.RSAPublicKey;
import java.time.Duration;
import java.time.Instant;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

public class StrolchOidcClientTest {

	private HttpServer server;
	private URI baseUri;
	private KeyPair signingKey;
	private AtomicReference<JWKSet> jwks;
	private AtomicReference<byte[]> tokenResponse;
	private AtomicReference<String> tokenRequestBody;
	private AtomicReference<String> tokenRequestAuthorization;
	private AtomicInteger tokenStatus;
	private AtomicInteger discoveryStatus;
	private AtomicReference<String> discoveryErrorBody;
	private AtomicInteger discoveryRedirects;
	private AtomicInteger jwksRedirects;
	private AtomicInteger tokenRedirects;

	@BeforeEach
	public void startProvider() throws Exception {
		this.signingKey = generateKeyPair();
		this.jwks = new AtomicReference<>(publicJwks(this.signingKey, "key-1"));
		this.tokenResponse = new AtomicReference<>();
		this.tokenRequestBody = new AtomicReference<>();
		this.tokenRequestAuthorization = new AtomicReference<>();
		this.tokenStatus = new AtomicInteger(200);
		this.discoveryStatus = new AtomicInteger(200);
		this.discoveryErrorBody = new AtomicReference<>("private-provider-response");
		this.discoveryRedirects = new AtomicInteger();
		this.jwksRedirects = new AtomicInteger();
		this.tokenRedirects = new AtomicInteger();
		this.server = HttpServer.create(new InetSocketAddress(InetAddress.getByName("127.0.0.1"), 0), 0);
		this.baseUri = URI.create("http://127.0.0.1:" + this.server.getAddress().getPort());
		this.server.createContext("/issuer/.well-known/openid-configuration", this::handleDiscovery);
		this.server.createContext("/jwks", this::handleJwks);
		this.server.createContext("/token", this::handleToken);
		this.server.createContext("/discovery-redirect", exchange -> {
			this.discoveryRedirects.incrementAndGet();
			respond(exchange, 200, "{}");
		});
		this.server.createContext("/jwks-redirect", exchange -> {
			this.jwksRedirects.incrementAndGet();
			respond(exchange, 200, "{}");
		});
		this.server.createContext("/token-redirect", exchange -> {
			this.tokenRedirects.incrementAndGet();
			respond(exchange, 200, "{}");
		});
		this.server.start();
	}

	@AfterEach
	public void stopProvider() {
		this.server.stop(0);
	}

	@Test
	public void shouldBeginAuthorizationWithBoundStateNonceAndPkceS256() throws Exception {
		StrolchOidcClient client = newClient("client-secret");
		OidcAuthorizationTransaction transaction = client.beginAuthorization();
		Map<String, String> parameters = parseQuery(transaction.authorizationUri().getRawQuery());

		assertEquals("code", parameters.get("response_type"));
		assertEquals("openid", parameters.get("scope"));
		assertEquals("S256", parameters.get("code_challenge_method"));
		assertEquals(transaction.state(), parameters.get("state"));
		assertEquals(43, transaction.state().length());
		assertTrue(parameters.containsKey("nonce"));
		assertEquals("http://127.0.0.1:8181/oidc/callback", parameters.get("redirect_uri"));
		String expectedChallenge = CodeChallenge.compute(CodeChallengeMethod.S256,
				new CodeVerifier(transaction.codeVerifier())).getValue();
		assertEquals(expectedChallenge, parameters.get("code_challenge"));
	}

	@Test
	public void shouldPreserveDiscoveryNetworkFailureCause() throws Exception {
		int port;
		try (ServerSocket socket = new ServerSocket(0, 0, InetAddress.getByName("127.0.0.1"))) {
			port = socket.getLocalPort();
		}
		OidcClientConfiguration configuration = new OidcClientConfiguration(
				URI.create("http://127.0.0.1:" + port + "/issuer"), "client-id", "client-secret",
				URI.create("http://127.0.0.1:8181/oidc/callback"), Set.of("RS256"), true, Duration.ofSeconds(2),
				Duration.ofSeconds(3), Duration.ofSeconds(2), Duration.ofMinutes(5));

		OidcException failure = assertThrows(OidcException.class, () -> new StrolchOidcClient(configuration));
		Throwable cause = failure;
		while (cause != null && !(cause instanceof IOException))
			cause = cause.getCause();
		assertTrue(cause != null, "Expected the refused discovery request cause to be preserved");
	}

	@Test
	public void shouldPreserveNonSuccessDiscoveryHttpStatusWithoutResponseDetails() {
		for (int status : List.of(302, 403, 429, 503)) {
			this.discoveryStatus.set(status);
			OidcException failure = assertThrows(OidcException.class, () -> newClient("client-secret"));
			assertEquals(status, failure.httpStatus().orElseThrow());
			assertEquals("OIDC metadata endpoint returned an unexpected status", failure.getMessage());
			assertFalse(failure.getMessage().contains(this.discoveryErrorBody.get()));
		}
	}

	@Test
	public void shouldUseConfiguredScopesInAuthorizationAndOmitThemFromTokenRequests() throws Exception {
		List<String> scopes = List.of("openid", "profile", "groups");
		StrolchOidcClient client = new StrolchOidcClient(configuration("client-secret", scopes));
		OidcAuthorizationTransaction transaction = client.beginAuthorization();
		assertEquals("openid profile groups", parseQuery(transaction.authorizationUri().getRawQuery()).get("scope"));
		setSignedToken(claims(transaction.nonce(), issuer(), "configured-subject", "client-id", null, Instant.now(),
				Instant.now().plusSeconds(120)), this.signingKey, "key-1", JWSAlgorithm.RS256);
		assertEquals("configured-subject",
				client.exchangeAuthorizationResponse(transaction, transaction.state(), "auth-code").subject());
		assertFalse(parseQuery(this.tokenRequestBody.get()).containsKey("scope"));

		StrolchOidcClient publicClient = new StrolchOidcClient(configuration(null, scopes));
		OidcAuthorizationTransaction publicTransaction = publicClient.beginAuthorization();
		setSignedToken(claims(publicTransaction.nonce(), issuer(), "public-configured-subject", "client-id", null,
				Instant.now(), Instant.now().plusSeconds(120)), this.signingKey, "key-1", JWSAlgorithm.RS256);
		assertEquals("public-configured-subject", publicClient.exchangeAuthorizationResponse(publicTransaction,
				publicTransaction.state(), "auth-code").subject());
		assertFalse(parseQuery(this.tokenRequestBody.get()).containsKey("scope"));
	}

	@Test
	public void shouldExchangeCodeAndReturnOnlyVerifiedIdentity() throws Exception {
		StrolchOidcClient client = newClient("top-secret-client-secret");
		OidcAuthorizationTransaction transaction = client.beginAuthorization();
		setSignedToken(claims(transaction.nonce(), issuer(), "subject-123", "client-id", null, Instant.now(),
				Instant.now().plusSeconds(120)), this.signingKey, "key-1", JWSAlgorithm.RS256);

		VerifiedOidcIdentity identity = client.exchangeAuthorizationResponse(transaction, transaction.state(), "auth-code");

		assertEquals(issuer(), identity.issuer());
		assertEquals("subject-123", identity.subject());
		assertEquals("alice", identity.stringClaim("preferred_username").orElseThrow());
		assertEquals(List.of("viewer"), identity.stringListClaim("groups").orElseThrow());
		assertTrue(this.tokenRequestBody.get().contains("code_verifier="));
		assertTrue(this.tokenRequestBody.get().contains("redirect_uri="));
		assertTrue(this.tokenRequestAuthorization.get().startsWith("Basic "));
		String basic = new String(java.util.Base64.getDecoder().decode(
				this.tokenRequestAuthorization.get().substring("Basic ".length())), StandardCharsets.UTF_8);
		assertEquals("client-id:top-secret-client-secret", basic);
		assertFalse(identity.claims().containsKey("access_token"));
	}

	@Test
	public void shouldSendClientIdForPublicClientAndAllowTransactionOnlyOnce() throws Exception {
		StrolchOidcClient client = newClient(null);
		OidcAuthorizationTransaction transaction = client.beginAuthorization();
		setSignedToken(claims(transaction.nonce(), issuer(), "public-subject", "client-id", null, Instant.now(),
				Instant.now().plusSeconds(120)), this.signingKey, "key-1", JWSAlgorithm.RS256);

		assertThrows(OidcException.class,
				() -> client.exchangeAuthorizationResponse(transaction, "incorrect-state", "auth-code"));
		assertEquals("public-subject",
				client.exchangeAuthorizationResponse(transaction, transaction.state(), "auth-code").subject());
		assertTrue(this.tokenRequestBody.get().contains("client_id=client-id"));
		assertFalse(parseQuery(this.tokenRequestBody.get()).containsKey("scope"));
		assertThrows(OidcException.class,
				() -> client.exchangeAuthorizationResponse(transaction, transaction.state(), "replayed-code"));
	}

	@Test
	public void shouldRejectExpiredTransaction() throws Exception {
		OidcClientConfiguration configuration = configuration("client-secret", Duration.ofMillis(1));
		StrolchOidcClient client = new StrolchOidcClient(configuration);
		OidcAuthorizationTransaction transaction = client.beginAuthorization();
		Thread.sleep(10);
		assertThrows(OidcException.class,
				() -> client.exchangeAuthorizationResponse(transaction, transaction.state(), "auth-code"));
	}

	@Test
	public void shouldRejectInvalidIssuerAudienceAuthorizedPartyAndExpiry() throws Exception {
		assertClaimsRejected(claims("nonce-placeholder", "https://wrong-issuer.example", "subject", "client-id", null,
				Instant.now(), Instant.now().plusSeconds(120)));
		assertClaimsRejected(claims("nonce-placeholder", issuer(), "subject", "other-client", null, Instant.now(),
				Instant.now().plusSeconds(120)));
		assertClaimsRejected(claims("nonce-placeholder", issuer(), "subject", List.of("client-id", "other-client"),
				"other-client", Instant.now(), Instant.now().plusSeconds(120)));
		assertClaimsRejected(claims("nonce-placeholder", issuer(), "subject", "client-id", null,
				Instant.now().minusSeconds(120), Instant.now().minusSeconds(60)));
		JWTClaimsSet missingExpiration = new JWTClaimsSet.Builder().issuer(issuer()).subject("subject")
				.audience("client-id").issueTime(new Date()).claim("nonce", "nonce-placeholder").build();
		assertClaimsRejected(missingExpiration);
		JWTClaimsSet malformedAuthorizedParty = new JWTClaimsSet.Builder().issuer(issuer()).subject("subject")
				.audience("client-id").issueTime(new Date()).expirationTime(Date.from(Instant.now().plusSeconds(120)))
				.claim("nonce", "nonce-placeholder").claim("azp", 42).build();
		assertClaimsRejected(malformedAuthorizedParty);
	}

	@Test
	public void shouldRejectInvalidNonceSignatureAndDisallowedAlgorithm() throws Exception {
		StrolchOidcClient client = newClient("client-secret");
		OidcAuthorizationTransaction wrongNonce = client.beginAuthorization();
		setSignedToken(claims("not-the-nonce", issuer(), "subject", "client-id", null, Instant.now(),
				Instant.now().plusSeconds(120)), this.signingKey, "key-1", JWSAlgorithm.RS256);
		assertThrows(OidcException.class,
				() -> client.exchangeAuthorizationResponse(wrongNonce, wrongNonce.state(), "auth-code"));

		OidcAuthorizationTransaction wrongKey = client.beginAuthorization();
		KeyPair otherKey = generateKeyPair();
		setSignedToken(claims(wrongKey.nonce(), issuer(), "subject", "client-id", null, Instant.now(),
				Instant.now().plusSeconds(120)), otherKey, "key-1", JWSAlgorithm.RS256);
		assertThrows(OidcException.class,
				() -> client.exchangeAuthorizationResponse(wrongKey, wrongKey.state(), "auth-code"));

		OidcAuthorizationTransaction disallowedAlgorithm = client.beginAuthorization();
		setSignedToken(claims(disallowedAlgorithm.nonce(), issuer(), "subject", "client-id", null, Instant.now(),
				Instant.now().plusSeconds(120)), this.signingKey, "key-1", JWSAlgorithm.PS256);
		assertThrows(OidcException.class, () -> client.exchangeAuthorizationResponse(disallowedAlgorithm,
				disallowedAlgorithm.state(), "auth-code"));
	}

	@Test
	public void shouldRejectMissingIdTokenAndKeepDiagnosticsSecretFree() throws Exception {
		StrolchOidcClient client = newClient("do-not-log-this-secret");
		OidcAuthorizationTransaction transaction = client.beginAuthorization();
		this.tokenResponse.set("{\"access_token\":\"access\",\"token_type\":\"Bearer\",\"expires_in\":60}"
				.getBytes(StandardCharsets.UTF_8));
		OidcException missingToken = assertThrows(OidcException.class,
				() -> client.exchangeAuthorizationResponse(transaction, transaction.state(), "sensitive-auth-code"));
		assertFalse(missingToken.getMessage().contains("sensitive-auth-code"));
		assertFalse(missingToken.getMessage().contains("do-not-log-this-secret"));

		OidcAuthorizationTransaction providerError = client.beginAuthorization();
		this.tokenStatus.set(400);
		this.tokenResponse.set("{\"error\":\"invalid_grant\",\"error_description\":\"do-not-log-this-secret\"}"
				.getBytes(StandardCharsets.UTF_8));
		OidcException failure = assertThrows(OidcException.class,
				() -> client.exchangeAuthorizationResponse(providerError, providerError.state(), "sensitive-auth-code"));
		assertFalse(failure.getMessage().contains("sensitive-auth-code"));
		assertFalse(failure.getMessage().contains("do-not-log-this-secret"));
	}

	@Test
	public void shouldRefreshJwksAndRejectHttpRedirects() throws Exception {
		StrolchOidcClient client = newClient("client-secret");
		KeyPair rotatedKey = generateKeyPair();
		this.jwks.set(publicJwks(rotatedKey, "key-2"));
		OidcAuthorizationTransaction rotated = client.beginAuthorization();
		setSignedToken(claims(rotated.nonce(), issuer(), "rotated-subject", "client-id", null, Instant.now(),
				Instant.now().plusSeconds(120)), rotatedKey, "key-2", JWSAlgorithm.RS256);
		assertEquals("rotated-subject",
				client.exchangeAuthorizationResponse(rotated, rotated.state(), "auth-code").subject());

		OidcAuthorizationTransaction jwksRedirect = client.beginAuthorization();
		this.jwks.set(null);
		setSignedToken(claims(jwksRedirect.nonce(), issuer(), "subject", "client-id", null, Instant.now(),
				Instant.now().plusSeconds(120)), this.signingKey, "key-1", JWSAlgorithm.RS256);
		assertThrows(OidcException.class,
				() -> client.exchangeAuthorizationResponse(jwksRedirect, jwksRedirect.state(), "auth-code"));
		assertEquals(0, this.jwksRedirects.get());

		OidcAuthorizationTransaction tokenRedirect = client.beginAuthorization();
		this.tokenResponse.set(null);
		this.tokenStatus.set(302);
		assertThrows(OidcException.class,
				() -> client.exchangeAuthorizationResponse(tokenRedirect, tokenRedirect.state(), "auth-code"));
		assertEquals(0, this.tokenRedirects.get());
	}

	@Test
	public void shouldRejectInsecureDiscoveryEndpointsAndRedirects() throws Exception {
		this.server.stop(0);
		this.server = HttpServer.create(new InetSocketAddress(InetAddress.getByName("127.0.0.1"),
				this.baseUri.getPort()), 0);
		this.server.createContext("/issuer/.well-known/openid-configuration", exchange -> {
			String metadata = discoveryJson().replace("\"token_endpoint\":\"" + this.baseUri + "/token\"",
					"\"token_endpoint\":\"http://not-loopback.example/token\"");
			respond(exchange, 200, metadata);
		});
		this.server.start();
		assertThrows(OidcException.class, () -> new StrolchOidcClient(configuration("client-secret")));

		this.server.stop(0);
		this.server = HttpServer.create(new InetSocketAddress(InetAddress.getByName("127.0.0.1"),
				this.baseUri.getPort()), 0);
		this.server.createContext("/issuer/.well-known/openid-configuration", exchange -> {
			exchange.getResponseHeaders().set("Location", this.baseUri + "/discovery-redirect");
			exchange.sendResponseHeaders(302, -1);
			exchange.close();
		});
		this.server.createContext("/discovery-redirect", exchange -> {
			this.discoveryRedirects.incrementAndGet();
			respond(exchange, 200, discoveryJson());
		});
		this.server.start();
		assertThrows(OidcException.class, () -> new StrolchOidcClient(configuration("client-secret")));
		assertEquals(0, this.discoveryRedirects.get());
	}

	@Test
	public void shouldOnlyAllowHttpsOrExplicitLoopbackDevelopmentHttp() {
		assertThrows(IllegalArgumentException.class,
				() -> OidcEndpointValidator.validate(URI.create("http://idp.example"), true, "endpoint"));
		assertThrows(IllegalArgumentException.class,
				() -> OidcEndpointValidator.validate(URI.create("http://127.0.0.1"), false, "endpoint"));
		assertThrows(IllegalArgumentException.class,
				() -> OidcEndpointValidator.validate(URI.create("https://user@idp.example"), false, "endpoint"));
		assertTrue(OidcEndpointValidator.isLoopbackHost("127.0.0.1"));
		assertTrue(OidcEndpointValidator.isLoopbackHost("::1"));
		assertThrows(IllegalArgumentException.class,
				() -> configuration("secret", Duration.ofMinutes(16)));
		assertThrows(IllegalArgumentException.class, () -> new OidcClientConfiguration(URI.create(issuer()),
				"client-id", "secret", URI.create("http://127.0.0.1/callback"), Set.of("RS256"), true,
				Duration.ofNanos(1), Duration.ofSeconds(3), Duration.ofSeconds(2), Duration.ofMinutes(5)));
		assertThrows(IllegalArgumentException.class, () -> new OidcClientConfiguration(URI.create(issuer()),
				"client-id", "secret", URI.create("http://127.0.0.1/callback"), Set.of("RS256"), true,
				Duration.ofSeconds(2), Duration.ofSeconds(3), Duration.ofMinutes(6), Duration.ofMinutes(5)));
	}

	@Test
	public void shouldValidateScopesAndPreserveDefaultScopes() {
		URI issuer = URI.create(issuer());
		URI redirectUri = URI.create("http://127.0.0.1:8181/oidc/callback");
		assertEquals(List.of("openid"), new OidcClientConfiguration(issuer, "client-id", null, redirectUri,
				Set.of("RS256"), true).scopes());
		assertEquals(List.of("openid"), OidcClientConfiguration.withDefaults(issuer, "client-id", null, redirectUri,
				true).scopes());
		assertEquals(List.of("openid"), configuration("secret").scopes());

		OidcClientConfiguration custom = new OidcClientConfiguration(issuer, "client-id", null, redirectUri,
				Set.of("RS256"), true, List.of("openid", "profile", "groups"));
		assertEquals(List.of("openid", "profile", "groups"), custom.scopes());
		assertThrows(UnsupportedOperationException.class, () -> custom.scopes().add("email"));

		assertThrows(IllegalArgumentException.class, () -> new OidcClientConfiguration(issuer, "client-id", null,
				redirectUri, Set.of("RS256"), true, List.of("profile")));
		for (String invalid : List.of("bad scope", "bad\"scope", "bad\\scope", "bad\u0001scope"))
			assertThrows(IllegalArgumentException.class, () -> new OidcClientConfiguration(issuer, "client-id", null,
					redirectUri, Set.of("RS256"), true, List.of("openid", invalid)));
		assertThrows(IllegalArgumentException.class, () -> new OidcClientConfiguration(issuer, "client-id", null,
				redirectUri, Set.of("RS256"), true, List.of("openid", "openid")));
		assertThrows(IllegalArgumentException.class, () -> new OidcClientConfiguration(issuer, "client-id", null,
				redirectUri, Set.of("RS256"), true, List.of("openid", "s".repeat(257))));
		List<String> tooManyScopes = java.util.stream.IntStream.range(0, 32).mapToObj(index -> "scope" + index)
				.collect(java.util.stream.Collectors.toCollection(java.util.ArrayList::new));
		tooManyScopes.add("openid");
		assertThrows(IllegalArgumentException.class, () -> new OidcClientConfiguration(issuer, "client-id", null,
				redirectUri, Set.of("RS256"), true, tooManyScopes));
	}

	private void assertClaimsRejected(JWTClaimsSet claims) throws Exception {
		StrolchOidcClient client = newClient("client-secret");
		OidcAuthorizationTransaction transaction = client.beginAuthorization();
		JWTClaimsSet.Builder builder = new JWTClaimsSet.Builder(claims).claim("nonce", transaction.nonce());
		setSignedToken(builder.build(), this.signingKey, "key-1", JWSAlgorithm.RS256);
		assertThrows(OidcException.class,
				() -> client.exchangeAuthorizationResponse(transaction, transaction.state(), "auth-code"));
	}

	private StrolchOidcClient newClient(String clientSecret) throws OidcException {
		return new StrolchOidcClient(configuration(clientSecret));
	}

	private OidcClientConfiguration configuration(String clientSecret) {
		return configuration(clientSecret, Duration.ofMinutes(5));
	}

	private OidcClientConfiguration configuration(String clientSecret, Duration transactionLifetime) {
		return new OidcClientConfiguration(URI.create(issuer()), "client-id", clientSecret,
				URI.create("http://127.0.0.1:8181/oidc/callback"), Set.of("RS256"), true, Duration.ofSeconds(2),
				Duration.ofSeconds(3), Duration.ofSeconds(2), transactionLifetime);
	}

	private OidcClientConfiguration configuration(String clientSecret, List<String> scopes) {
		return new OidcClientConfiguration(URI.create(issuer()), "client-id", clientSecret,
				URI.create("http://127.0.0.1:8181/oidc/callback"), Set.of("RS256"), true, scopes);
	}

	private String issuer() {
		return this.baseUri + "/issuer";
	}

	private String discoveryJson() {
		return "{" + "\"issuer\":\"" + issuer() + "\"," + "\"authorization_endpoint\":\"" + this.baseUri
				+ "/authorize\"," + "\"token_endpoint\":\"" + this.baseUri + "/token\"," + "\"jwks_uri\":\""
				+ this.baseUri + "/jwks\"," + "\"response_types_supported\":[\"code\"],"
				+ "\"subject_types_supported\":[\"public\"],"
				+ "\"id_token_signing_alg_values_supported\":[\"RS256\"],"
				+ "\"code_challenge_methods_supported\":[\"S256\"],"
				+ "\"token_endpoint_auth_methods_supported\":[\"client_secret_basic\",\"none\"]}";
	}

	private JWTClaimsSet claims(String nonce, String issuer, String subject, Object audience, String authorizedParty,
			Instant issuedAt, Instant expiration) {
		JWTClaimsSet.Builder builder = new JWTClaimsSet.Builder().issuer(issuer).subject(subject).issueTime(Date.from(issuedAt))
				.expirationTime(Date.from(expiration)).claim("nonce", nonce).claim("preferred_username", "alice")
				.claim("groups", List.of("viewer"));
		if (audience instanceof String stringAudience)
			builder.audience(stringAudience);
		else if (audience instanceof List<?> values)
			builder.audience(values.stream().map(String.class::cast).toList());
		if (authorizedParty != null)
			builder.claim("azp", authorizedParty);
		return builder.build();
	}

	private void setSignedToken(JWTClaimsSet claims, KeyPair keyPair, String keyId, JWSAlgorithm algorithm)
			throws Exception {
		SignedJWT signedJWT = new SignedJWT(new JWSHeader.Builder(algorithm).keyID(keyId).build(), claims);
		signedJWT.sign(new RSASSASigner((RSAPrivateKey) keyPair.getPrivate()));
		this.tokenResponse.set(("{\"access_token\":\"access-token\",\"token_type\":\"Bearer\","
				+ "\"expires_in\":120,\"id_token\":\"" + signedJWT.serialize() + "\"}")
				.getBytes(StandardCharsets.UTF_8));
	}

	private static JWKSet publicJwks(KeyPair keyPair, String keyId) {
		return new JWKSet(publicJwk(keyPair, keyId).toPublicJWK());
	}

	private static RSAKey publicJwk(KeyPair keyPair, String keyId) {
		return new RSAKey.Builder((RSAPublicKey) keyPair.getPublic()).keyID(keyId).algorithm(JWSAlgorithm.RS256).build();
	}

	private static KeyPair generateKeyPair() throws Exception {
		KeyPairGenerator keyPairGenerator = KeyPairGenerator.getInstance("RSA");
		keyPairGenerator.initialize(2048);
		return keyPairGenerator.generateKeyPair();
	}

	private void handleDiscovery(HttpExchange exchange) throws IOException {
		int status = this.discoveryStatus.get();
		respond(exchange, status, status == 200 ? discoveryJson() : this.discoveryErrorBody.get());
	}

	private void handleJwks(HttpExchange exchange) throws IOException {
		JWKSet current = this.jwks.get();
		if (current == null) {
			exchange.getResponseHeaders().set("Location", this.baseUri + "/jwks-redirect");
			exchange.sendResponseHeaders(302, -1);
			exchange.close();
			return;
		}
		respond(exchange, 200, current.toString());
	}

	private void handleToken(HttpExchange exchange) throws IOException {
		this.tokenRequestBody.set(new String(exchange.getRequestBody().readAllBytes(), StandardCharsets.UTF_8));
		this.tokenRequestAuthorization.set(exchange.getRequestHeaders().getFirst("Authorization"));
		if (this.tokenStatus.get() == 302) {
			exchange.getResponseHeaders().set("Location", this.baseUri + "/token-redirect");
			exchange.sendResponseHeaders(302, -1);
			exchange.close();
			return;
		}
		respond(exchange, this.tokenStatus.get(), new String(this.tokenResponse.get(), StandardCharsets.UTF_8));
	}

	private static void respond(HttpExchange exchange, int status, String body) throws IOException {
		byte[] bytes = body.getBytes(StandardCharsets.UTF_8);
		exchange.getResponseHeaders().set("Content-Type", "application/json");
		exchange.sendResponseHeaders(status, bytes.length);
		try (var output = exchange.getResponseBody()) {
			output.write(bytes);
		}
	}

	private static Map<String, String> parseQuery(String query) {
		Map<String, String> parameters = new HashMap<>();
		for (String parameter : query.split("&")) {
			String[] parts = parameter.split("=", 2);
			parameters.put(URLDecoder.decode(parts[0], StandardCharsets.UTF_8),
					parts.length == 1 ? "" : URLDecoder.decode(parts[1], StandardCharsets.UTF_8));
		}
		return parameters;
	}
}