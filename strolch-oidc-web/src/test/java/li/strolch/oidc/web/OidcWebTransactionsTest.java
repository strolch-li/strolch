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