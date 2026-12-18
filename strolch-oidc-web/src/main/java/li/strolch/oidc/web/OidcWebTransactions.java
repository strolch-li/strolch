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

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.SecureRandom;
import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.util.Base64;
import java.util.HashMap;
import java.util.Map;
import java.util.regex.Pattern;

final class OidcWebTransactions {
	private static final SecureRandom RANDOM = new SecureRandom();
	private static final Pattern BINDING = Pattern.compile("[A-Za-z0-9_-]{43}");

	private final Clock clock;
	private final int capacity;
	private record Entry(OidcWebTransaction transaction, Instant expiresAt) {
	}

	private final Duration lifetime;
	private final Map<String, Entry> pending = new HashMap<>();

	OidcWebTransactions(Clock clock, int capacity, Duration lifetime) {
		this.clock = clock;
		this.capacity = capacity;
		this.lifetime = lifetime;
	}

	synchronized String add(OidcWebTransaction transaction) {
		purgeExpired();
		if (this.pending.size() >= this.capacity)
			return null;
		byte[] bytes = new byte[32];
		String binding;
		do {
			RANDOM.nextBytes(bytes);
			binding = Base64.getUrlEncoder().withoutPadding().encodeToString(bytes);
		} while (this.pending.containsKey(hash(binding)));
		Instant configuredExpiry = this.clock.instant().plus(this.lifetime);
		Instant expiresAt = transaction.expiresAt().isBefore(configuredExpiry) ? transaction.expiresAt() : configuredExpiry;
		this.pending.put(hash(binding), new Entry(transaction, expiresAt));
		return binding;
	}

	synchronized OidcWebTransaction take(String binding, String state) {
		purgeExpired();
		if (binding == null || !BINDING.matcher(binding).matches() || state == null || state.length() > 8192)
			return null;
		String key = hash(binding);
		Entry entry = this.pending.get(key);
		if (entry == null || !constantTimeEquals(entry.transaction().state(), state))
			return null;
		return this.pending.remove(key).transaction();
	}

	synchronized int size() {
		purgeExpired();
		return this.pending.size();
	}

	private void purgeExpired() {
		Instant now = this.clock.instant();
		this.pending.values().removeIf(entry -> !now.isBefore(entry.expiresAt()));
	}

	private static boolean constantTimeEquals(String expected, String actual) {
		if (expected == null || actual == null || expected.length() != actual.length())
			return false;
		return MessageDigest.isEqual(expected.getBytes(StandardCharsets.US_ASCII),
				actual.getBytes(StandardCharsets.US_ASCII));
	}

	private static String hash(String binding) {
		try {
			byte[] digest = MessageDigest.getInstance("SHA-256").digest(binding.getBytes(StandardCharsets.US_ASCII));
			return Base64.getEncoder().encodeToString(digest);
		} catch (java.security.NoSuchAlgorithmException e) {
			throw new IllegalStateException(e);
		}
	}
}