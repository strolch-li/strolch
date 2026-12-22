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

import li.strolch.oidc.VerifiedOidcIdentity;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.SecureRandom;
import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Base64;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

final class OidcWebLinkTransactions {
	private static final SecureRandom RANDOM = new SecureRandom();
	private static final Pattern TOKEN = Pattern.compile("[A-Za-z0-9_-]{43}");

	record LinkAuthorization(OidcWebTransaction transaction, String providerId,
			OidcWebLinkSession initiatingSession) implements OidcWebTransaction {
		@Override
		public java.net.URI authorizationUri() {
			return this.transaction.authorizationUri();
		}

		@Override
		public String state() {
			return this.transaction.state();
		}

		@Override
		public Instant expiresAt() {
			return this.transaction.expiresAt().isBefore(this.initiatingSession.expiresAt())
					? this.transaction.expiresAt() : this.initiatingSession.expiresAt();
		}
	}

	private record PendingEntry(String binding, LinkAuthorization transaction, Instant expiresAt) {
	}

	private record StagedEntry(String stageId, String cookieTokenHash, String providerId,
			OidcWebLinkSession initiatingSession, VerifiedOidcIdentity identity, Instant expiresAt) {
	}

	record StagedCookie(String stageId, String cookieToken, Instant expiresAt) {
	}

	record StagedIdentity(String stageId, String providerId, OidcWebLinkSession initiatingSession,
			VerifiedOidcIdentity identity, Instant expiresAt) {
	}

	record PendingStage(String stageId, String providerId, Instant expiresAt) {
	}

	private final Clock clock;
	private final Duration lifetime;
	private final int capacity;
	private final Map<String, PendingEntry> pending = new HashMap<>();
	private final Map<String, StagedEntry> staged = new HashMap<>();

	OidcWebLinkTransactions(Clock clock, int capacity, Duration lifetime) {
		this.clock = clock;
		this.capacity = capacity;
		this.lifetime = lifetime;
	}

	synchronized String add(OidcWebTransaction transaction, String providerId, OidcWebLinkSession initiatingSession) {
		purgeExpired();
		if (this.pending.size() + this.staged.size() >= this.capacity)
			return null;
		LinkAuthorization linkTransaction = new LinkAuthorization(transaction, providerId, initiatingSession);
		Instant configuredExpiry = this.clock.instant().plus(this.lifetime);
		Instant expiresAt = linkTransaction.expiresAt().isBefore(configuredExpiry)
				? linkTransaction.expiresAt() : configuredExpiry;
		if (!this.clock.instant().isBefore(expiresAt))
			return null;
		String binding = randomToken();
		this.pending.put(hash(binding), new PendingEntry(binding, linkTransaction, expiresAt));
		return binding;
	}

	synchronized String bindingForState(String state) {
		purgeExpired();
		if (state == null || state.length() > 8192)
			return null;
		String match = null;
		for (PendingEntry entry : this.pending.values()) {
			if (!constantTimeEquals(entry.transaction().state(), state))
				continue;
			if (match != null)
				return null;
			match = entry.binding();
		}
		return match;
	}

	synchronized LinkAuthorization take(String binding, String state) {
		purgeExpired();
		if (binding == null || !TOKEN.matcher(binding).matches() || state == null || state.length() > 8192)
			return null;
		String key = hash(binding);
		PendingEntry entry = this.pending.get(key);
		if (entry == null || !constantTimeEquals(entry.transaction().state(), state))
			return null;
		this.pending.remove(key);
		return entry.transaction();
	}

	synchronized StagedCookie stage(LinkAuthorization transaction, VerifiedOidcIdentity identity) {
		purgeExpired();
		if (this.pending.size() + this.staged.size() >= this.capacity)
			return null;
		Instant configuredExpiry = this.clock.instant().plus(this.lifetime);
		Instant expiresAt = transaction.expiresAt().isBefore(configuredExpiry)
				? transaction.expiresAt() : configuredExpiry;
		if (!this.clock.instant().isBefore(expiresAt))
			return null;
		String stageId = randomToken();
		while (this.staged.containsKey(hash(stageId)))
			stageId = randomToken();
		String cookieToken = randomToken();
		this.staged.put(hash(stageId), new StagedEntry(stageId, hash(cookieToken), transaction.providerId(),
				transaction.initiatingSession(), identity, expiresAt));
		return new StagedCookie(stageId, cookieToken, expiresAt);
	}

	synchronized List<PendingStage> listStages(OidcWebLinkSession session) {
		purgeExpired();
		List<PendingStage> result = new ArrayList<>();
		for (StagedEntry entry : this.staged.values()) {
			if (sameSession(entry.initiatingSession(), session))
				result.add(new PendingStage(entry.stageId(), entry.providerId(), entry.expiresAt()));
		}
		result.sort(Comparator.comparing(PendingStage::stageId));
		return List.copyOf(result);
	}

	synchronized StagedIdentity takeStage(String stageId, String cookieToken, OidcWebLinkSession session) {
		purgeExpired();
		if (stageId == null || !TOKEN.matcher(stageId).matches() || cookieToken == null
				|| !TOKEN.matcher(cookieToken).matches())
			return null;
		String key = hash(stageId);
		StagedEntry entry = this.staged.get(key);
		if (entry == null || !constantTimeEquals(entry.cookieTokenHash(), hash(cookieToken))
				|| !sameSession(entry.initiatingSession(), session))
			return null;
		this.staged.remove(key);
		return new StagedIdentity(entry.stageId(), entry.providerId(), entry.initiatingSession(), entry.identity(),
				entry.expiresAt());
	}

	synchronized int size() {
		purgeExpired();
		return this.pending.size() + this.staged.size();
	}

	private void purgeExpired() {
		Instant now = this.clock.instant();
		this.pending.values().removeIf(entry -> !now.isBefore(entry.expiresAt()));
		this.staged.values().removeIf(entry -> !now.isBefore(entry.expiresAt()));
	}

	private static boolean sameSession(OidcWebLinkSession expected, OidcWebLinkSession actual) {
		return actual != null && expected.userId().equals(actual.userId()) && expected.sessionId().equals(actual.sessionId());
	}

	private static String randomToken() {
		byte[] bytes = new byte[32];
		RANDOM.nextBytes(bytes);
		return Base64.getUrlEncoder().withoutPadding().encodeToString(bytes);
	}

	private static boolean constantTimeEquals(String expected, String actual) {
		if (expected == null || actual == null || expected.length() != actual.length())
			return false;
		return MessageDigest.isEqual(expected.getBytes(StandardCharsets.US_ASCII),
				actual.getBytes(StandardCharsets.US_ASCII));
	}

	private static String hash(String token) {
		try {
			byte[] digest = MessageDigest.getInstance("SHA-256").digest(token.getBytes(StandardCharsets.US_ASCII));
			return Base64.getEncoder().encodeToString(digest);
		} catch (java.security.NoSuchAlgorithmException e) {
			throw new IllegalStateException(e);
		}
	}
}