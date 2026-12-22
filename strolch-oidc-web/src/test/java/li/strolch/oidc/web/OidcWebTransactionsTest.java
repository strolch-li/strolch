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

import jakarta.servlet.http.HttpServletRequest;
import jakarta.ws.rs.Path;
import jakarta.ws.rs.core.HttpHeaders;
import jakarta.ws.rs.core.UriInfo;
import li.strolch.oidc.VerifiedOidcIdentityFixture;
import org.junit.jupiter.api.Test;

import java.net.URI;
import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.time.ZoneId;
import java.time.ZoneOffset;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.Executors;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class OidcWebTransactionsTest {
	@Test
	void browserEndpointsUseStrolchPrefixAndCallbackRequiresIt() throws Exception {
		assertEquals("strolch/oidc", OidcWebResource.class.getAnnotation(Path.class).value());
		assertEquals("login", OidcWebResource.class.getMethod("login", HttpServletRequest.class, HttpHeaders.class)
				.getAnnotation(Path.class)
				.value());
		assertEquals("callback", OidcWebResource.class.getMethod("callback", HttpServletRequest.class, UriInfo.class)
				.getAnnotation(Path.class)
				.value());

		var configuration = new OidcWebConfiguration(URI.create("https://intruvia.example/api/v1/strolch/oidc/callback"),
				URI.create("https://intruvia.example/"), URI.create("https://intruvia.example/#sso-pending"),
				URI.create("https://intruvia.example/#sso-denied"), URI.create("https://intruvia.example/#sso-failed"),
				false);
		assertEquals("/api/v1/strolch/oidc/callback", configuration.transactionCookiePath());
		assertThrows(IllegalArgumentException.class, () -> new OidcWebConfiguration(
				URI.create("https://intruvia.example/api/v1/oidc/callback"), URI.create("https://intruvia.example/"),
				URI.create("https://intruvia.example/#sso-pending"), URI.create("https://intruvia.example/#sso-denied"),
				URI.create("https://intruvia.example/#sso-failed"), false));
	}

	@Test
	void linkResourceUsesFixedSameOriginCallbackAndContextBoundCookies() {
		assertEquals("strolch/oidc/link", OidcWebLinkResource.class.getAnnotation(Path.class).value());
		var configuration = new OidcWebLinkConfiguration(
				URI.create("https://intruvia.example/api/v2/strolch/oidc/link/callback"),
				URI.create("https://intruvia.example/account/link"), false);
		assertEquals("/api/v2/strolch/oidc/link", configuration.confirmationCookiePath());
		assertTrue(configuration.transactionCookie("binding", false).isHttpOnly());
		assertTrue(configuration.transactionCookie("binding", false).isSecure());
		assertEquals("LAX", configuration.transactionCookie("binding", false).getSameSite().name());
		assertEquals("STRICT", configuration.confirmationCookie("stage", "token", false).getSameSite().name());
		assertThrows(IllegalArgumentException.class, () -> new OidcWebLinkConfiguration(
				URI.create("https://intruvia.example/api/v2/strolch/oidc/link/callback"),
				URI.create("https://evil.example/account/link"), false));
		assertThrows(IllegalArgumentException.class, () -> new OidcWebLinkConfiguration(
				URI.create("http://intruvia.example/api/v2/strolch/oidc/link/callback"),
				URI.create("http://intruvia.example/account/link"), true));
	}

	@Test
	void linkTransactionAndStageAreBoundedSingleUseAndSessionSpecific() {
		var clock = new MutableClock(Instant.parse("2026-01-01T00:00:00Z"));
		var transactions = new OidcWebLinkTransactions(clock, 1, Duration.ofMinutes(5));
		var session = new OidcWebLinkSession("user-1", "session-1", clock.instant().plusSeconds(600));
		var transaction = new Transaction("link-state", clock.instant().plusSeconds(300));
		String binding = transactions.add(transaction, "provider-a", session);

		assertNotNull(binding);
		assertNotNull(transactions.bindingForState("link-state"));
		assertNull(transactions.take(binding, "wrong-state"));
		assertNull(transactions.add(new Transaction("other", clock.instant().plusSeconds(300)), "provider-a", session),
				"Pending transaction capacity must be bounded");

		var taken = transactions.take(binding, "link-state");
		assertNotNull(taken);
		assertNull(transactions.take(binding, "link-state"), "An authorization transaction must be one-use");
		var verifiedIdentity = VerifiedOidcIdentityFixture.create("https://issuer.example", "subject-1");
		var staged = transactions.stage(taken, verifiedIdentity);
		assertNotNull(staged);
		assertEquals(1, transactions.size());
		assertNull(transactions.add(new Transaction("other", clock.instant().plusSeconds(300)), "provider-a", session),
				"Staged identities must count against transaction capacity");
		assertTrue(transactions.listStages(session).size() == 1);
		assertFalse(transactions.listStages(new OidcWebLinkSession("user-2", "session-2",
				clock.instant().plusSeconds(300))).size() > 0);
		assertNull(transactions.takeStage(staged.stageId(), staged.cookieToken(),
				new OidcWebLinkSession("user-2", "session-2", clock.instant().plusSeconds(300))));
		var consumed = transactions.takeStage(staged.stageId(), staged.cookieToken(), session);
		assertNotNull(consumed);
		assertEquals("subject-1", consumed.identity().subject());
		assertNull(transactions.takeStage(staged.stageId(), staged.cookieToken(), session),
				"A confirmation stage must be one-use");
		assertEquals(0, transactions.size());
	}

	@Test
	void linkStagesExpireAndCannotBeConsumedAfterTheInitiatingSessionExpires() {
		var clock = new MutableClock(Instant.parse("2026-01-01T00:00:00Z"));
		var transactions = new OidcWebLinkTransactions(clock, 1, Duration.ofSeconds(2));
		var session = new OidcWebLinkSession("user-1", "session-1", clock.instant().plusSeconds(1));
		var transaction = new Transaction("expiring-state", clock.instant().plusSeconds(60));
		String binding = transactions.add(transaction, "provider-a", session);
		assertNotNull(binding);
		clock.advance(Duration.ofSeconds(1));
		assertNull(transactions.take(binding, "expiring-state"));
		assertEquals(0, transactions.size());
	}

	@Test
	void bindingIsRandomAndStateMismatchDoesNotConsumeTheTransaction() {
		var transactions = new OidcWebTransactions(Clock.systemUTC(), 2, Duration.ofMinutes(5));
		var first = transactions.add(new Transaction("state-1", Instant.now().plusSeconds(30)));
		var second = transactions.add(new Transaction("state-2", Instant.now().plusSeconds(30)));

		assertNotNull(first);
		assertNotNull(second);
		assertTrue(first.matches("[A-Za-z0-9_-]{43}"));
		assertNull(transactions.take(first, "wrong-state"));
		assertEquals("state-1", transactions.take(first, "state-1").state());
	}

	@Test
	void transactionIsSingleUseAndCapacityIsBounded() {
		var transactions = new OidcWebTransactions(Clock.systemUTC(), 1, Duration.ofMinutes(5));
		var transaction = new Transaction("state", Instant.now().plusSeconds(30));
		String binding = transactions.add(transaction);

		assertNotNull(binding);
		assertNull(transactions.add(new Transaction("other", Instant.now().plusSeconds(30))));
		assertEquals(transaction, transactions.take(binding, "state"));
		assertNull(transactions.take(binding, "state"));
	}

	@Test
	void expiredTransactionsArePurged() {
		var clock = new MutableClock(Instant.parse("2026-01-01T00:00:00Z"));
		var transactions = new OidcWebTransactions(clock, 1, Duration.ofMinutes(5));
		String binding = transactions.add(new Transaction("state", clock.instant().plusSeconds(5)));
		clock.advance(Duration.ofSeconds(5));

		assertNull(transactions.take(binding, "state"));
		assertEquals(0, transactions.size());
	}

	@Test
	void configuredLifetimeAlsoBoundsServerSideRetention() {
		var clock = new MutableClock(Instant.parse("2026-01-01T00:00:00Z"));
		var transactions = new OidcWebTransactions(clock, 1, Duration.ofSeconds(1));
		String binding = transactions.add(new Transaction("state", clock.instant().plusSeconds(600)));
		clock.advance(Duration.ofSeconds(1));

		assertNull(transactions.take(binding, "state"));
		assertEquals(0, transactions.size());
	}

	@Test
	void concurrentCallbacksConsumeAValidTransactionOnlyOnce() throws Exception {
		var transactions = new OidcWebTransactions(Clock.systemUTC(), 1, Duration.ofMinutes(5));
		String binding = transactions.add(new Transaction("state", Instant.now().plusSeconds(30)));
		var start = new CountDownLatch(1);
		var consumed = new AtomicInteger();
		try (var executor = Executors.newFixedThreadPool(8)) {
			for (int i = 0; i < 32; i++) {
				executor.submit(() -> {
					start.await();
					if (transactions.take(binding, "state") != null)
						consumed.incrementAndGet();
					return null;
				});
			}
			start.countDown();
		}
		assertEquals(1, consumed.get());
	}

	private record Transaction(String state, Instant expiresAt) implements OidcWebTransaction {
		@Override
		public URI authorizationUri() {
			return URI.create("https://idp.example/authorize");
		}
	}

	private static final class MutableClock extends Clock {
		private Instant instant;

		private MutableClock(Instant instant) {
			this.instant = instant;
		}

		private void advance(Duration duration) {
			this.instant = this.instant.plus(duration);
		}

		@Override
		public ZoneId getZone() {
			return ZoneOffset.UTC;
		}

		@Override
		public Clock withZone(ZoneId zone) {
			return this;
		}

		@Override
		public Instant instant() {
			return this.instant;
		}
	}
}