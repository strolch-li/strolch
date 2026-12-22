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
import java.util.regex.Pattern;

/** Fixed same-origin redirects and bounded cookie policy for the opt-in browser linking resource. */
public final class OidcWebLinkConfiguration {
	public static final String RESOURCE_PATH = "strolch/oidc/link";
	public static final String CALLBACK_PATH = "callback";
	public static final String START_PATH = "start";
	public static final String PENDING_PATH = "pending";
	public static final String CONFIRM_PATH = "confirm";
	public static final String BINDINGS_PATH = "bindings";
	public static final String UNLINK_PATH = "unlink";
	public static final String DEFAULT_TRANSACTION_COOKIE_PREFIX = "StrolchOidcLinkTransaction";
	public static final String DEFAULT_CONFIRMATION_COOKIE_PREFIX = "StrolchOidcLinkConfirmation";
	public static final Duration DEFAULT_TRANSACTION_LIFETIME = Duration.ofMinutes(5);
	public static final int DEFAULT_MAX_PENDING_TRANSACTIONS = 256;
	private static final Pattern COOKIE_NAME = Pattern.compile("[!#$%&'*+.^_`|~0-9A-Za-z-]{1,96}");

	private final URI callbackUri;
	private final URI confirmationUri;
	private final String transactionCookiePrefix;
	private final String confirmationCookiePrefix;
	private final boolean secureCookie;
	private final boolean allowHttpLoopbackForDevelopment;
	private final Duration transactionLifetime;
	private final int maxPendingTransactions;

	public OidcWebLinkConfiguration(URI callbackUri, URI confirmationUri, String transactionCookiePrefix,
			String confirmationCookiePrefix, boolean secureCookie, boolean allowHttpLoopbackForDevelopment,
			Duration transactionLifetime, int maxPendingTransactions) {
		this.callbackUri = validateCallback(callbackUri, allowHttpLoopbackForDevelopment);
		this.confirmationUri = validateConfirmation(confirmationUri, this.callbackUri);
		if (transactionCookiePrefix == null || !COOKIE_NAME.matcher(transactionCookiePrefix).matches())
			throw new IllegalArgumentException("OIDC link transaction cookie prefix is invalid");
		if (confirmationCookiePrefix == null || !COOKIE_NAME.matcher(confirmationCookiePrefix).matches())
			throw new IllegalArgumentException("OIDC link confirmation cookie prefix is invalid");
		if (transactionCookiePrefix.equals(confirmationCookiePrefix))
			throw new IllegalArgumentException("OIDC link cookie prefixes must be different");
		if ("https".equalsIgnoreCase(this.callbackUri.getScheme()) && !secureCookie)
			throw new IllegalArgumentException("HTTPS OIDC link callbacks require Secure cookies");
		if ("http".equalsIgnoreCase(this.callbackUri.getScheme()) && secureCookie)
			throw new IllegalArgumentException("Loopback HTTP development requires non-Secure link cookies");
		if (transactionLifetime == null || transactionLifetime.compareTo(Duration.ofMillis(1)) < 0
				|| transactionLifetime.compareTo(Duration.ofMinutes(15)) > 0)
			throw new IllegalArgumentException("OIDC link transaction lifetime must be between 1 ms and 15 minutes");
		if (maxPendingTransactions < 1 || maxPendingTransactions > 2048)
			throw new IllegalArgumentException("OIDC link transaction capacity must be between 1 and 2048");
		this.transactionCookiePrefix = transactionCookiePrefix;
		this.confirmationCookiePrefix = confirmationCookiePrefix;
		this.secureCookie = secureCookie;
		this.allowHttpLoopbackForDevelopment = allowHttpLoopbackForDevelopment;
		this.transactionLifetime = transactionLifetime;
		this.maxPendingTransactions = maxPendingTransactions;
	}

	public OidcWebLinkConfiguration(URI callbackUri, URI confirmationUri, boolean allowHttpLoopbackForDevelopment) {
		this(callbackUri, confirmationUri, DEFAULT_TRANSACTION_COOKIE_PREFIX, DEFAULT_CONFIRMATION_COOKIE_PREFIX,
				callbackUri != null && "https".equalsIgnoreCase(callbackUri.getScheme()), allowHttpLoopbackForDevelopment,
				DEFAULT_TRANSACTION_LIFETIME, DEFAULT_MAX_PENDING_TRANSACTIONS);
	}

	public URI callbackUri() {
		return this.callbackUri;
	}

	public URI confirmationUri() {
		return this.confirmationUri;
	}

	public String transactionCookieName(String binding) {
		return this.transactionCookiePrefix + "_" + binding;
	}

	public String confirmationCookieName(String stageId) {
		return this.confirmationCookiePrefix + "_" + stageId;
	}

	public String confirmationCookiePath() {
		String callbackPath = this.callbackUri.getRawPath();
		return callbackPath.substring(0, callbackPath.length() - CALLBACK_PATH.length() - 1);
	}

	public Duration transactionLifetime() {
		return this.transactionLifetime;
	}

	public int maxPendingTransactions() {
		return this.maxPendingTransactions;
	}

	public boolean allowHttpLoopbackForDevelopment() {
		return this.allowHttpLoopbackForDevelopment;
	}

	public String origin() {
		return this.callbackUri.getScheme().toLowerCase(Locale.ROOT) + "://" + this.callbackUri.getRawAuthority();
	}

	public NewCookie transactionCookie(String binding, boolean clear) {
		return new NewCookie.Builder(transactionCookieName(binding))
				.value(clear ? "" : binding)
				.path(this.callbackUri.getRawPath())
				.httpOnly(true)
				.secure(this.secureCookie)
				.sameSite(NewCookie.SameSite.LAX)
				.maxAge(cookieMaxAge(clear))
				.build();
	}

	public NewCookie confirmationCookie(String stageId, String token, boolean clear) {
		return new NewCookie.Builder(confirmationCookieName(stageId))
				.value(clear ? "" : token)
				.path(confirmationCookiePath())
				.httpOnly(true)
				.secure(this.secureCookie)
				.sameSite(NewCookie.SameSite.STRICT)
				.maxAge(cookieMaxAge(clear))
				.build();
	}

	private int cookieMaxAge(boolean clear) {
		return clear ? 0 : (int) Math.max(1, (this.transactionLifetime.toMillis() + 999) / 1000);
	}

	private static URI validateCallback(URI uri, boolean allowHttpLoopbackForDevelopment) {
		if (uri == null || !uri.isAbsolute() || uri.getHost() == null || uri.getRawUserInfo() != null
				|| uri.getRawQuery() != null || uri.getRawFragment() != null || uri.getRawPath() == null
				|| !uri.getRawPath().endsWith("/" + RESOURCE_PATH + "/" + CALLBACK_PATH))
			throw new IllegalArgumentException("OIDC link callback URI must end in /strolch/oidc/link/callback");
		String scheme = uri.getScheme();
		if ("https".equalsIgnoreCase(scheme))
			return uri;
		if ("http".equalsIgnoreCase(scheme) && allowHttpLoopbackForDevelopment && isLoopback(uri.getHost()))
			return uri;
		throw new IllegalArgumentException("OIDC link callback must use HTTPS except for loopback development");
	}

	private static URI validateConfirmation(URI confirmation, URI callback) {
		if (confirmation == null || !confirmation.isAbsolute() || confirmation.getHost() == null
				|| confirmation.getRawUserInfo() != null || confirmation.getRawQuery() != null
				|| confirmation.getRawFragment() != null || !sameOrigin(confirmation, callback))
			throw new IllegalArgumentException("OIDC link confirmation URL must be a fixed same-origin URL");
		return confirmation;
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