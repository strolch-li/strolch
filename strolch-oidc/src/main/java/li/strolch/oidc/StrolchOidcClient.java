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
import com.nimbusds.jose.KeySourceException;
import com.nimbusds.jose.jwk.JWKSet;
import com.nimbusds.jose.proc.JWSVerificationKeySelector;
import com.nimbusds.jose.proc.SecurityContext;
import com.nimbusds.jwt.JWT;
import com.nimbusds.jwt.JWTClaimsSet;
import com.nimbusds.jwt.proc.BadJWTException;
import com.nimbusds.jwt.proc.DefaultJWTProcessor;
import com.nimbusds.oauth2.sdk.AuthorizationCode;
import com.nimbusds.oauth2.sdk.AuthorizationCodeGrant;
import com.nimbusds.oauth2.sdk.ResponseType;
import com.nimbusds.oauth2.sdk.Scope;
import com.nimbusds.oauth2.sdk.TokenRequest;
import com.nimbusds.oauth2.sdk.auth.ClientAuthentication;
import com.nimbusds.oauth2.sdk.auth.ClientSecretBasic;
import com.nimbusds.oauth2.sdk.auth.Secret;
import com.nimbusds.oauth2.sdk.http.HTTPRequest;
import com.nimbusds.oauth2.sdk.http.HTTPResponse;
import com.nimbusds.oauth2.sdk.id.ClientID;
import com.nimbusds.oauth2.sdk.id.State;
import com.nimbusds.oauth2.sdk.pkce.CodeChallengeMethod;
import com.nimbusds.oauth2.sdk.pkce.CodeVerifier;
import com.nimbusds.openid.connect.sdk.AuthenticationRequest;
import com.nimbusds.openid.connect.sdk.Nonce;
import com.nimbusds.openid.connect.sdk.OIDCTokenResponse;
import com.nimbusds.openid.connect.sdk.op.OIDCProviderMetadata;
import com.nimbusds.openid.connect.sdk.token.OIDCTokens;
import com.nimbusds.oauth2.sdk.util.JSONObjectUtils;
import net.minidev.json.JSONObject;

import java.io.IOException;
import java.io.InputStream;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse.BodyHandlers;
import java.nio.charset.StandardCharsets;
import java.security.SecureRandom;
import java.text.ParseException;
import java.time.Instant;
import java.util.Base64;
import java.util.Date;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

public final class StrolchOidcClient {

	private static final int MAX_METADATA_BYTES = 1_048_576;
	private static final SecureRandom RANDOM = new SecureRandom();
	private static final int MAX_AUTHORIZATION_CODE_LENGTH = 8_192;

	private record ProviderConfiguration(OIDCProviderMetadata metadata, Set<JWSAlgorithm> signingAlgorithms) {
	}

	private final OidcClientConfiguration configuration;
	private final HttpClient httpClient;
	private final OIDCProviderMetadata providerMetadata;
	private final Set<JWSAlgorithm> signingAlgorithms;
	private final String clientBinding;

	public StrolchOidcClient(OidcClientConfiguration configuration) throws OidcException {
		this.configuration = configuration;
		this.httpClient = HttpClient.newBuilder()
				.connectTimeout(configuration.connectTimeout())
				.followRedirects(HttpClient.Redirect.NEVER)
				.build();
		this.clientBinding = configuration.issuer() + "\n" + configuration.clientId() + "\n"
				+ configuration.redirectUri();
		ProviderConfiguration providerConfiguration = resolveMetadata();
		this.providerMetadata = providerConfiguration.metadata();
		this.signingAlgorithms = providerConfiguration.signingAlgorithms();
	}

	public OidcAuthorizationTransaction beginAuthorization() throws OidcException {
		String state = randomToken();
		String nonce = randomToken();
		String verifierValue = randomToken();
		CodeVerifier verifier;
		try {
			verifier = new CodeVerifier(verifierValue);
		} catch (IllegalArgumentException e) {
			throw new OidcException("Could not create an OIDC PKCE transaction");
		}
		AuthenticationRequest request = new AuthenticationRequest.Builder(ResponseType.CODE, configuredScopes(),
				new ClientID(this.configuration.clientId()), this.configuration.redirectUri())
			.endpointURI(this.providerMetadata.getAuthorizationEndpointURI())
			.state(new State(state))
			.nonce(new Nonce(nonce))
			.codeChallenge(verifier, CodeChallengeMethod.S256)
			.build();
		return new OidcAuthorizationTransaction(request.toURI(), state, nonce, verifierValue, this.clientBinding,
				Instant.now().plus(this.configuration.transactionLifetime()));
	}

	public VerifiedOidcIdentity exchangeAuthorizationResponse(OidcAuthorizationTransaction transaction,
			String callbackState, String authorizationCode) throws OidcException {
		if (transaction == null || !this.clientBinding.equals(transaction.clientBinding()))
			throw new OidcException("OIDC authorization transaction does not belong to this client");
		transaction.consume(callbackState, Instant.now());
		if (authorizationCode == null || authorizationCode.isBlank()
				|| authorizationCode.length() > MAX_AUTHORIZATION_CODE_LENGTH)
			throw new OidcException("OIDC authorization code is missing");

		JWT idToken = exchangeCode(transaction, authorizationCode);
		JWTClaimsSet claims = verifyIdToken(idToken, transaction.nonce());
		String issuer = claims.getIssuer();
		String subject = claims.getSubject();
		return new VerifiedOidcIdentity(issuer, subject, claims.getClaims());
	}

	private JWT exchangeCode(OidcAuthorizationTransaction transaction, String authorizationCode)
			throws OidcException {
		try {
			AuthorizationCodeGrant grant = new AuthorizationCodeGrant(new AuthorizationCode(authorizationCode),
					this.configuration.redirectUri(), new CodeVerifier(transaction.codeVerifier()));
			TokenRequest tokenRequest;
			if (this.configuration.clientSecret() == null) {
				tokenRequest = new TokenRequest(this.providerMetadata.getTokenEndpointURI(),
						new ClientID(this.configuration.clientId()), grant, null);
			} else {
				ClientAuthentication clientAuthentication = new ClientSecretBasic(
						new ClientID(this.configuration.clientId()), new Secret(this.configuration.clientSecret()));
				tokenRequest = new TokenRequest(this.providerMetadata.getTokenEndpointURI(), clientAuthentication, grant,
						null);
			}
			HTTPRequest request = tokenRequest.toHTTPRequest();
			request.setConnectTimeout(timeoutMillis(this.configuration.connectTimeout()));
			request.setReadTimeout(timeoutMillis(this.configuration.requestTimeout()));
			request.setFollowRedirects(false);
			HTTPResponse response = request.send();
			if (response.getStatusCode() != 200)
				throw new OidcException("OIDC token endpoint rejected the authorization code");
			OIDCTokenResponse tokenResponse = OIDCTokenResponse.parse(response);
			OIDCTokens tokens = tokenResponse.getOIDCTokens();
			if (tokens == null || tokens.getIDToken() == null)
				throw new OidcException("OIDC token response did not contain an ID token");
			return tokens.getIDToken();
		} catch (OidcException e) {
			throw e;
		} catch (Exception e) {
			throw new OidcException("OIDC authorization code exchange failed");
		}
	}

	private Scope configuredScopes() {
		return Scope.parse(String.join(" ", this.configuration.scopes()));
	}

	private JWTClaimsSet verifyIdToken(JWT idToken, String expectedNonce) throws OidcException {
		DefaultJWTProcessor<SecurityContext> processor = new DefaultJWTProcessor<>();
		processor.setJWSKeySelector(new JWSVerificationKeySelector<>(this.signingAlgorithms, this::getJwks));
		processor.setJWTClaimsSetVerifier((claims, context) -> validateClaims(claims, expectedNonce));
		try {
			return processor.process(idToken.serialize(), null);
		} catch (Exception e) {
			throw new OidcException("OIDC ID token validation failed");
		}
	}

	private void validateClaims(JWTClaimsSet claims, String expectedNonce) throws BadJWTException {
		try {
			if (!this.configuration.issuer().toString().equals(claims.getIssuer()))
				throw new BadJWTException("Issuer claim did not match");
			if (claims.getSubject() == null || claims.getSubject().isBlank())
				throw new BadJWTException("Subject claim is missing");
			List<String> audiences = claims.getAudience();
			if (audiences == null || !audiences.contains(this.configuration.clientId()))
				throw new BadJWTException("Audience claim did not include this client");
			String authorizedParty = claims.getStringClaim("azp");
			if ((audiences.size() > 1 || authorizedParty != null)
					&& !this.configuration.clientId().equals(authorizedParty))
				throw new BadJWTException("Authorized party claim did not match this client");

			Instant now = Instant.now();
			Instant earliest = now.minus(this.configuration.clockSkew());
			Instant latest = now.plus(this.configuration.clockSkew());
			Date expiration = claims.getExpirationTime();
			Date issuedAt = claims.getIssueTime();
			Date notBefore = claims.getNotBeforeTime();
			if (expiration == null || expiration.toInstant().isBefore(earliest))
				throw new BadJWTException("Expiration claim is missing or expired");
			if (issuedAt == null || issuedAt.toInstant().isAfter(latest))
				throw new BadJWTException("Issued-at claim is missing or in the future");
			if (notBefore != null && notBefore.toInstant().isAfter(latest))
				throw new BadJWTException("Not-before claim is in the future");
			String nonce = claims.getStringClaim("nonce");
			if (nonce == null || !MessageDigestSupport.equals(expectedNonce, nonce))
				throw new BadJWTException("Nonce claim did not match");
		} catch (ParseException e) {
			throw new BadJWTException("Malformed registered claim");
		}
	}

	private List<com.nimbusds.jose.jwk.JWK> getJwks(com.nimbusds.jose.jwk.JWKSelector selector,
			SecurityContext context) throws KeySourceException {
		try {
			return selector.select(JWKSet.parse(fetchJson(this.providerMetadata.getJWKSetURI())));
		} catch (Exception e) {
			throw new KeySourceException("Could not retrieve OIDC signing keys");
		}
	}

	private ProviderConfiguration resolveMetadata() throws OidcException {
		String issuer = this.configuration.issuer().toString();
		String discoveryPath = issuer.endsWith("/") ? ".well-known/openid-configuration"
				: "/.well-known/openid-configuration";
		URI discoveryUri = URI.create(issuer + discoveryPath);
		try {
			String json = fetchJson(discoveryUri);
			JSONObject discovery = JSONObjectUtils.parse(json);
			OIDCProviderMetadata metadata = OIDCProviderMetadata.parse(discovery);
			if (metadata.getIssuer() == null || !issuer.equals(metadata.getIssuer().getValue()))
				throw new OidcException("OIDC discovery issuer did not match the configured issuer");
			validateDiscoveredEndpoint(metadata.getAuthorizationEndpointURI(), "authorization endpoint");
			validateDiscoveredEndpoint(metadata.getTokenEndpointURI(), "token endpoint");
			validateDiscoveredEndpoint(metadata.getJWKSetURI(), "JWKS endpoint");
			if (!containsString(discovery.get("response_types_supported"), "code"))
				throw new OidcException("OIDC provider does not advertise the authorization-code response type");
			if (!containsString(discovery.get("code_challenge_methods_supported"), "S256"))
				throw new OidcException("OIDC provider does not advertise PKCE S256 support");
			String requiredAuthMethod = this.configuration.clientSecret() == null ? "none" : "client_secret_basic";
			Object authMethods = discovery.get("token_endpoint_auth_methods_supported");
			if ((authMethods == null && this.configuration.clientSecret() == null)
					|| (authMethods != null && !containsString(authMethods, requiredAuthMethod)))
				throw new OidcException("OIDC provider does not support the configured client authentication method");

			Object advertisedAlgorithms = discovery.get("id_token_signing_alg_values_supported");
			Set<JWSAlgorithm> algorithms = new HashSet<>();
			if (advertisedAlgorithms instanceof List<?> values) {
				for (Object value : values) {
					if (value instanceof String algorithm
							&& this.configuration.allowedSigningAlgorithms().contains(algorithm))
						algorithms.add(JWSAlgorithm.parse(algorithm));
				}
			}
			if (algorithms.isEmpty())
				throw new OidcException("OIDC provider has no configured ID-token signing algorithm");
			return new ProviderConfiguration(metadata, Set.copyOf(algorithms));
		} catch (OidcException e) {
			throw e;
		} catch (Exception e) {
			throw new OidcException("Unable to retrieve valid OIDC discovery metadata", e);
		}
	}


	private void validateDiscoveredEndpoint(URI endpoint, String name) throws OidcException {
		try {
			OidcEndpointValidator.validate(endpoint, this.configuration.allowHttpLoopbackForDevelopment(), name);
		} catch (IllegalArgumentException e) {
			throw new OidcException("OIDC " + name + " must use HTTPS");
		}
	}

	private String fetchJson(URI uri) throws OidcException {
		try {
			HttpRequest request = HttpRequest.newBuilder(uri)
					.timeout(this.configuration.requestTimeout())
					.header("Accept", "application/json")
					.GET()
					.build();
			java.net.http.HttpResponse<InputStream> response = this.httpClient.send(request,
					BodyHandlers.ofInputStream());
			try (InputStream input = response.body()) {
				if (response.statusCode() != 200)
					throw new OidcException("OIDC metadata endpoint returned an unexpected status", null,
							response.statusCode());
				byte[] bytes = input.readNBytes(MAX_METADATA_BYTES + 1);
				if (bytes.length > MAX_METADATA_BYTES)
					throw new OidcException("OIDC metadata response exceeded the size limit");
				return new String(bytes, StandardCharsets.UTF_8);
			}
		} catch (OidcException e) {
			throw e;
		} catch (InterruptedException e) {
			Thread.currentThread().interrupt();
			throw new OidcException("OIDC metadata request was interrupted", e);
		} catch (IOException | RuntimeException e) {
			throw new OidcException("OIDC metadata request failed", e);
		}
	}

	private static boolean containsString(Object value, String expected) {
		if (!(value instanceof List<?> values))
			return false;
		return values.stream().anyMatch(expected::equals);
	}

	private static String randomToken() {
		byte[] bytes = new byte[32];
		RANDOM.nextBytes(bytes);
		return Base64.getUrlEncoder().withoutPadding().encodeToString(bytes);
	}

	private static int timeoutMillis(java.time.Duration timeout) {
		return Math.toIntExact(timeout.toMillis());
	}

	private static final class MessageDigestSupport {

		private MessageDigestSupport() {
		}

		private static boolean equals(String left, String right) {
			return left != null && right != null
					&& java.security.MessageDigest.isEqual(left.getBytes(StandardCharsets.UTF_8),
							right.getBytes(StandardCharsets.UTF_8));
		}
	}
}