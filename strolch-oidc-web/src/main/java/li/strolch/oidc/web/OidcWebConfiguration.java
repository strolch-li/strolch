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
package li.strolch.oidc.web;

import jakarta.ws.rs.core.NewCookie;

import java.net.URI;
import java.time.Duration;
import java.util.Locale;
import java.util.Objects;
import java.util.regex.Pattern;

/** Fixed application URLs and bounded browser-transaction policy for {@link OidcWebResource}. */
public final class OidcWebConfiguration {
	public static final String RESOURCE_PATH = "strolch/oidc";
	public static final String CALLBACK_PATH = "callback";
	public static final String LOGIN_PATH = "login";
	public static final String DEFAULT_TRANSACTION_COOKIE = "StrolchOidcTransaction";
	public static final Duration DEFAULT_TRANSACTION_LIFETIME = Duration.ofMinutes(5);
	public static final int DEFAULT_MAX_PENDING_TRANSACTIONS = 1024;
	private static final Pattern COOKIE_NAME = Pattern.compile("[!#$%&'*+.^_`|~0-9A-Za-z-]{1,128}");

	private final URI callbackUri;
	private final URI successUri;
	private final URI pendingUri;
	private final URI deniedUri;
	private final URI failedUri;
	private final String transactionCookie;
	private final boolean secureCookie;
	private final boolean allowHttpLoopbackForDevelopment;
	private final Duration transactionLifetime;
	private final int maxPendingTransactions;

	public OidcWebConfiguration(URI callbackUri, URI successUri, URI pendingUri, URI deniedUri, URI failedUri,
			String transactionCookie, boolean secureCookie, boolean allowHttpLoopbackForDevelopment,
			Duration transactionLifetime, int maxPendingTransactions) {
		this.callbackUri = validateCallback(callbackUri, allowHttpLoopbackForDevelopment);
		this.successUri = validateOutcome(successUri, this.callbackUri);
		this.pendingUri = validateOutcome(pendingUri, this.callbackUri);
		this.deniedUri = validateOutcome(deniedUri, this.callbackUri);
		this.failedUri = validateOutcome(failedUri, this.callbackUri);
		if (transactionCookie == null || !COOKIE_NAME.matcher(transactionCookie).matches())
			throw new IllegalArgumentException("OIDC transaction cookie name is invalid");
		if ("https".equalsIgnoreCase(this.callbackUri.getScheme()) && !secureCookie)
			throw new IllegalArgumentException("HTTPS OIDC callbacks require a Secure transaction cookie");
		if ("http".equalsIgnoreCase(this.callbackUri.getScheme()) && secureCookie)
			throw new IllegalArgumentException("Loopback HTTP development requires a non-Secure transaction cookie");
		if (transactionLifetime == null || transactionLifetime.compareTo(Duration.ofMillis(1)) < 0
				|| transactionLifetime.compareTo(Duration.ofMinutes(15)) > 0)
			throw new IllegalArgumentException("OIDC transaction lifetime must be between 1 ms and 15 minutes");
		if (maxPendingTransactions < 1 || maxPendingTransactions > 8192)
			throw new IllegalArgumentException("OIDC pending transaction capacity must be between 1 and 8192");
		this.transactionCookie = transactionCookie;
		this.secureCookie = secureCookie;
		this.allowHttpLoopbackForDevelopment = allowHttpLoopbackForDevelopment;
		this.transactionLifetime = transactionLifetime;
		this.maxPendingTransactions = maxPendingTransactions;
	}

	public OidcWebConfiguration(URI callbackUri, URI successUri, URI pendingUri, URI deniedUri, URI failedUri,
			boolean allowHttpLoopbackForDevelopment) {
		this(callbackUri, successUri, pendingUri, deniedUri, failedUri, DEFAULT_TRANSACTION_COOKIE,
				"https".equalsIgnoreCase(Objects.requireNonNull(callbackUri).getScheme()),
				allowHttpLoopbackForDevelopment, DEFAULT_TRANSACTION_LIFETIME, DEFAULT_MAX_PENDING_TRANSACTIONS);
	}

	public URI callbackUri() {
		return this.callbackUri;
	}

	public URI successUri() {
		return this.successUri;
	}

	public URI pendingUri() {
		return this.pendingUri;
	}

	public URI deniedUri() {
		return this.deniedUri;
	}

	public URI failedUri() {
		return this.failedUri;
	}

	public String transactionCookie() {
		return this.transactionCookie;
	}

	public String transactionCookiePath() {
		return this.callbackUri.getRawPath();
	}

	public boolean secureCookie() {
		return this.secureCookie;
	}

	public boolean allowHttpLoopbackForDevelopment() {
		return this.allowHttpLoopbackForDevelopment;
	}

	public Duration transactionLifetime() {
		return this.transactionLifetime;
	}

	public int maxPendingTransactions() {
		return this.maxPendingTransactions;
	}

	public NewCookie transactionCookie(String value, boolean clear) {
		int maxAge = clear ? 0 : (int) Math.max(1, (this.transactionLifetime.toMillis() + 999) / 1000);
		return new NewCookie.Builder(this.transactionCookie)
				.value(value)
				.path(transactionCookiePath())
				.httpOnly(true)
				.secure(this.secureCookie)
				.sameSite(NewCookie.SameSite.LAX)
				.maxAge(maxAge)
				.build();
	}

	public URI outcome(OidcWebLoginResult.Outcome outcome) {
		return switch (outcome) {
			case AUTHORIZED -> this.successUri;
			case PENDING -> this.pendingUri;
			case DENIED -> this.deniedUri;
			case FAILED -> this.failedUri;
		};
	}

	public String origin() {
		return this.callbackUri.getScheme().toLowerCase(Locale.ROOT) + "://" + this.callbackUri.getRawAuthority();
	}

	private static URI validateCallback(URI uri, boolean allowHttpLoopbackForDevelopment) {
		if (uri == null || !uri.isAbsolute() || uri.getHost() == null || uri.getRawUserInfo() != null
				|| uri.getRawQuery() != null || uri.getRawFragment() != null || uri.getRawPath() == null
				|| !uri.getRawPath().endsWith("/" + RESOURCE_PATH + "/" + CALLBACK_PATH))
			throw new IllegalArgumentException("OIDC callback URI must be fixed and end in /strolch/oidc/callback");
		String scheme = uri.getScheme();
		if ("https".equalsIgnoreCase(scheme))
			return uri;
		if ("http".equalsIgnoreCase(scheme) && allowHttpLoopbackForDevelopment && isLoopback(uri.getHost()))
			return uri;
		throw new IllegalArgumentException("OIDC callback must use HTTPS except for explicit loopback development");
	}

	private static URI validateOutcome(URI outcome, URI callback) {
		if (outcome == null || !outcome.isAbsolute() || outcome.getHost() == null || outcome.getRawUserInfo() != null
				|| outcome.getRawQuery() != null || !sameOrigin(outcome, callback))
			throw new IllegalArgumentException("OIDC outcome redirects must be fixed query-free URLs on the callback origin");
		return outcome;
	}

	private static boolean sameOrigin(URI left, URI right) {
		return left.getScheme().equalsIgnoreCase(right.getScheme()) && left.getHost().equalsIgnoreCase(right.getHost())
				&& effectivePort(left) == effectivePort(right);
	}

	private static int effectivePort(URI uri) {
		if (uri.getPort() >= 0)
			return uri.getPort();
		return "https".equalsIgnoreCase(uri.getScheme()) ? 443 : 80;
	}

	private static boolean isLoopback(String host) {
		String normalized = host.toLowerCase(Locale.ROOT);
		if (normalized.equals("localhost") || normalized.equals("::1") || normalized.equals("[::1]"))
			return true;
		if (!normalized.startsWith("127."))
			return false;
		String[] octets = normalized.split("\\.", -1);
		if (octets.length != 4)
			return false;
		for (String octet : octets) {
			try {
				if (octet.isEmpty() || Integer.parseInt(octet) > 255)
					return false;
			} catch (NumberFormatException e) {
				return false;
			}
		}
		return true;
	}
}