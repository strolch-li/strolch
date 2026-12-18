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

import java.net.URI;
import java.time.Duration;
import java.util.HashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;

public final class OidcClientConfiguration {

	private static final Duration MAX_HTTP_TIMEOUT = Duration.ofSeconds(60);
	private static final Duration MAX_CLOCK_SKEW = Duration.ofMinutes(5);
	private static final Duration MAX_TRANSACTION_LIFETIME = Duration.ofMinutes(15);
	private static final int MAX_SCOPE_COUNT = 32;
	private static final int MAX_SCOPE_LENGTH = 256;
	private static final List<String> DEFAULT_SCOPES = List.of("openid");
	private static final Set<String> SUPPORTED_ASYMMETRIC_ALGORITHMS = Set.of("RS256", "RS384", "RS512", "PS256",
			"PS384", "PS512", "ES256", "ES384", "ES512", "EdDSA");

	private final URI issuer;
	private final String clientId;
	private final String clientSecret;
	private final URI redirectUri;
	private final Set<String> allowedSigningAlgorithms;
	private final List<String> scopes;
	private final boolean allowHttpLoopbackForDevelopment;
	private final Duration connectTimeout;
	private final Duration requestTimeout;
	private final Duration clockSkew;
	private final Duration transactionLifetime;

	public OidcClientConfiguration(URI issuer, String clientId, String clientSecret, URI redirectUri,
			Set<String> allowedSigningAlgorithms, boolean allowHttpLoopbackForDevelopment) {
		this(issuer, clientId, clientSecret, redirectUri, allowedSigningAlgorithms, allowHttpLoopbackForDevelopment,
				Duration.ofSeconds(5), Duration.ofSeconds(10), Duration.ofSeconds(60), Duration.ofMinutes(5), DEFAULT_SCOPES);
	}

	public OidcClientConfiguration(URI issuer, String clientId, String clientSecret, URI redirectUri,
			Set<String> allowedSigningAlgorithms, boolean allowHttpLoopbackForDevelopment, List<String> scopes) {
		this(issuer, clientId, clientSecret, redirectUri, allowedSigningAlgorithms, allowHttpLoopbackForDevelopment,
				Duration.ofSeconds(5), Duration.ofSeconds(10), Duration.ofSeconds(60), Duration.ofMinutes(5), scopes);
	}

	public OidcClientConfiguration(URI issuer, String clientId, String clientSecret, URI redirectUri,
			Set<String> allowedSigningAlgorithms, boolean allowHttpLoopbackForDevelopment, Duration connectTimeout,
			Duration requestTimeout, Duration clockSkew, Duration transactionLifetime) {
		this(issuer, clientId, clientSecret, redirectUri, allowedSigningAlgorithms, allowHttpLoopbackForDevelopment,
				connectTimeout, requestTimeout, clockSkew, transactionLifetime, DEFAULT_SCOPES);
	}

	public OidcClientConfiguration(URI issuer, String clientId, String clientSecret, URI redirectUri,
			Set<String> allowedSigningAlgorithms, boolean allowHttpLoopbackForDevelopment, Duration connectTimeout,
			Duration requestTimeout, Duration clockSkew, Duration transactionLifetime, List<String> scopes) {
		this.issuer = Objects.requireNonNull(issuer, "issuer");
		this.clientId = requireNotBlank(clientId, "clientId");
		this.clientSecret = clientSecret == null || clientSecret.isEmpty() ? null : clientSecret;
		this.redirectUri = Objects.requireNonNull(redirectUri, "redirectUri");
		this.allowedSigningAlgorithms = Set.copyOf(Objects.requireNonNull(allowedSigningAlgorithms,
				"allowedSigningAlgorithms"));
		if (this.allowedSigningAlgorithms.isEmpty()
				|| !SUPPORTED_ASYMMETRIC_ALGORITHMS.containsAll(this.allowedSigningAlgorithms))
			throw new IllegalArgumentException("Only explicitly allowed asymmetric ID-token algorithms are supported");
		this.scopes = validateScopes(scopes);
		this.allowHttpLoopbackForDevelopment = allowHttpLoopbackForDevelopment;
		this.connectTimeout = requirePositive(connectTimeout, "connectTimeout", MAX_HTTP_TIMEOUT);
		this.requestTimeout = requirePositive(requestTimeout, "requestTimeout", MAX_HTTP_TIMEOUT);
		this.clockSkew = requireNonNegative(clockSkew, "clockSkew", MAX_CLOCK_SKEW);
		this.transactionLifetime = requirePositive(transactionLifetime, "transactionLifetime",
				MAX_TRANSACTION_LIFETIME);
		OidcEndpointValidator.validate(issuer, allowHttpLoopbackForDevelopment, "issuer");
		OidcEndpointValidator.validate(redirectUri, allowHttpLoopbackForDevelopment, "redirect URI");
		if (issuer.getRawQuery() != null || redirectUri.getRawQuery() != null)
			throw new IllegalArgumentException("The issuer and fixed redirect URI must not contain query strings");
	}

	public static OidcClientConfiguration withDefaults(URI issuer, String clientId, String clientSecret,
			URI redirectUri, boolean allowHttpLoopbackForDevelopment) {
		return new OidcClientConfiguration(issuer, clientId, clientSecret, redirectUri,
				Set.of("RS256", "PS256", "ES256", "EdDSA"), allowHttpLoopbackForDevelopment);
	}

	public static OidcClientConfiguration withDefaults(URI issuer, String clientId, String clientSecret,
			URI redirectUri, boolean allowHttpLoopbackForDevelopment, List<String> scopes) {
		return new OidcClientConfiguration(issuer, clientId, clientSecret, redirectUri,
				Set.of("RS256", "PS256", "ES256", "EdDSA"), allowHttpLoopbackForDevelopment, scopes);
	}

	public URI issuer() {
		return this.issuer;
	}

	public String clientId() {
		return this.clientId;
	}

	public String clientSecret() {
		return this.clientSecret;
	}

	public URI redirectUri() {
		return this.redirectUri;
	}

	public Set<String> allowedSigningAlgorithms() {
		return this.allowedSigningAlgorithms;
	}

	public List<String> scopes() {
		return this.scopes;
	}

	public boolean allowHttpLoopbackForDevelopment() {
		return this.allowHttpLoopbackForDevelopment;
	}

	public Duration connectTimeout() {
		return this.connectTimeout;
	}

	public Duration requestTimeout() {
		return this.requestTimeout;
	}

	public Duration clockSkew() {
		return this.clockSkew;
	}

	public Duration transactionLifetime() {
		return this.transactionLifetime;
	}

	private static String requireNotBlank(String value, String name) {
		if (value == null || value.isBlank())
			throw new IllegalArgumentException(name + " must not be blank");
		return value;
	}

	private static List<String> validateScopes(List<String> scopes) {
		Objects.requireNonNull(scopes, "scopes");
		if (scopes.isEmpty() || scopes.size() > MAX_SCOPE_COUNT)
			throw new IllegalArgumentException("Scopes must contain between 1 and " + MAX_SCOPE_COUNT + " values");

		Set<String> seen = new HashSet<>();
		for (String scope : scopes) {
			if (scope == null || scope.isEmpty() || scope.length() > MAX_SCOPE_LENGTH)
				throw new IllegalArgumentException("Each scope must contain between 1 and " + MAX_SCOPE_LENGTH + " characters");
			for (int i = 0; i < scope.length(); i++) {
				char character = scope.charAt(i);
				if (!(character == 0x21 || character >= 0x23 && character <= 0x5B
						|| character >= 0x5D && character <= 0x7E))
					throw new IllegalArgumentException("Scope contains a character not allowed by RFC 6749");
			}
			if (!seen.add(scope))
				throw new IllegalArgumentException("Scopes must not contain duplicates");
		}
		if (!seen.contains("openid"))
			throw new IllegalArgumentException("The openid scope is required");
		return List.copyOf(scopes);
	}

	private static Duration requirePositive(Duration value, String name, Duration maximum) {
		Objects.requireNonNull(value, name);
		if (value.isZero() || value.isNegative() || value.compareTo(maximum) > 0 || value.toMillis() == 0)
			throw new IllegalArgumentException(name + " is outside its supported positive range");
		return value;
	}

	private static Duration requireNonNegative(Duration value, String name, Duration maximum) {
		Objects.requireNonNull(value, name);
		if (value.isNegative() || value.compareTo(maximum) > 0)
			throw new IllegalArgumentException(name + " exceeds its supported range");
		return value;
	}
}