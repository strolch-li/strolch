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

import com.google.gson.JsonArray;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import jakarta.servlet.http.Cookie;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.ws.rs.WebApplicationException;
import jakarta.ws.rs.core.HttpHeaders;
import jakarta.ws.rs.core.MediaType;
import jakarta.ws.rs.core.MultivaluedHashMap;
import jakarta.ws.rs.core.MultivaluedMap;
import jakarta.ws.rs.core.NewCookie;
import jakarta.ws.rs.core.Response;
import li.strolch.oidc.OidcException;
import li.strolch.oidc.VerifiedOidcIdentityFixture;
import org.junit.jupiter.api.Test;

import java.net.URI;
import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.time.ZoneId;
import java.time.ZoneOffset;
import java.util.ArrayList;
import java.util.Date;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.function.Predicate;

import static org.junit.jupiter.api.Assertions.*;

class OidcWebLinkResourceTest {
	private static final String ORIGIN = "https://intruvia.example.org";
	private static final OidcWebLinkConfiguration CONFIGURATION = new OidcWebLinkConfiguration(
			URI.create(ORIGIN + "/api/v1/strolch/oidc/link/callback"), URI.create(ORIGIN + "/account/link"), false);

	@Test
	void explicitConfirmationListsAndUnlinksOnlyAfterPasswordProof() {
		TestClient client = new TestClient(Clock.systemUTC());
		TestApplication application = new TestApplication();
		OidcWebLinkResource resource = resource(CONFIGURATION, client, application, Clock.systemUTC());
		TestHeaders headers = new TestHeaders(ORIGIN);

		char[] startPassword = "local-password".toCharArray();
		Response start = resource.start(null, headers, startBody("provider-a", new String(startPassword)));
		assertArrayEquals(new char[startPassword.length], application.lastPassword);
		NewCookie transactionCookie = cookie(start, "", OidcWebLinkConfiguration.DEFAULT_TRANSACTION_COOKIE_PREFIX);
		assertTrue(transactionCookie.isHttpOnly());
		assertTrue(transactionCookie.isSecure());
		assertEquals(NewCookie.SameSite.LAX, transactionCookie.getSameSite());
		assertEquals("/api/v1/strolch/oidc/link/callback", transactionCookie.getPath());
		assertTrue(start.getEntity().toString().contains("https://idp.example/authorize"));

		Response callback = resource.callback(new Cookie[] {
				new Cookie(transactionCookie.getName(), transactionCookie.getValue())
		}, callbackParameters(client.lastState, "subject-1"));
		assertEquals(303, callback.getStatus());
		assertEquals(CONFIGURATION.confirmationUri(), callback.getLocation());
		assertNull(callback.getLocation().getRawQuery());
		assertFalse(callback.getCookies().values().stream().anyMatch(cookie -> cookie.getName().equals("ViewerSession")));
		assertEquals(0, callback.getCookies().get(transactionCookie.getName()).getMaxAge());
		NewCookie confirmationCookie = cookie(callback, "",
				OidcWebLinkConfiguration.DEFAULT_CONFIRMATION_COOKIE_PREFIX);
		assertTrue(confirmationCookie.isHttpOnly());
		assertTrue(confirmationCookie.isSecure());
		assertEquals(NewCookie.SameSite.STRICT, confirmationCookie.getSameSite());
		assertEquals("/api/v1/strolch/oidc/link", confirmationCookie.getPath());
		assertEquals(0, application.confirmations);

		Response pending = resource.pending(null, headers);
		JsonArray pendingStages = JsonParser.parseString(pending.getEntity().toString()).getAsJsonArray();
		assertEquals(1, pendingStages.size());
		String stageId = pendingStages.get(0).getAsJsonObject().get("stageId").getAsString();
		assertEquals("provider-a", pendingStages.get(0).getAsJsonObject().get("providerId").getAsString());

		Response confirmed = resource.confirm(new Cookie[] {
				new Cookie(confirmationCookie.getName(), confirmationCookie.getValue())
		}, null, headers, confirmBody(stageId));
		assertEquals(204, confirmed.getStatus());
		assertEquals(0, confirmed.getCookies().get(confirmationCookie.getName()).getMaxAge());
		assertEquals(1, application.confirmations);
		assertEquals(List.of(new OidcWebIdentityBinding("https://idp.example", "subject-1")), application.bindings);

		assertEquals(409, assertThrows(WebApplicationException.class, () -> resource.confirm(new Cookie[] {
				new Cookie(confirmationCookie.getName(), confirmationCookie.getValue())
		}, null, headers, confirmBody(stageId))).getResponse().getStatus());

		JsonArray linked = JsonParser.parseString(resource.bindings(null, headers).getEntity().toString()).getAsJsonArray();
		assertEquals(1, linked.size());
		assertEquals("subject-1", linked.get(0).getAsJsonObject().get("subject").getAsString());

		char[] wrongPassword = "wrong-password".toCharArray();
		assertEquals(403, assertThrows(WebApplicationException.class,
				() -> resource.unlink(null, headers, unlinkBody("https://idp.example", "subject-1",
						new String(wrongPassword))))
				.getResponse().getStatus());
		assertArrayEquals(new char[wrongPassword.length], application.lastPassword);
		assertEquals(1, application.bindings.size());

		char[] unlinkPassword = "local-password".toCharArray();
		assertEquals(204,
				resource.unlink(null, headers, unlinkBody("https://idp.example", "subject-1",
						new String(unlinkPassword))).getStatus());
		assertArrayEquals(new char[unlinkPassword.length], application.lastPassword);
		assertTrue(application.bindings.isEmpty());
	}

	@Test
	void confirmationIsBoundToTheSameSessionAndTabsCanCompleteOutOfOrder() {
		TestClient client = new TestClient(Clock.systemUTC());
		TestApplication application = new TestApplication();
		OidcWebLinkResource resource = resource(CONFIGURATION, client, application, Clock.systemUTC());
		TestHeaders headers = new TestHeaders(ORIGIN);

		Response firstStart = resource.start(null, headers, startBody("provider-a", "local-password"));
		Response secondStart = resource.start(null, headers, startBody("provider-a", "local-password"));
		NewCookie firstTransaction = cookie(firstStart, "", OidcWebLinkConfiguration.DEFAULT_TRANSACTION_COOKIE_PREFIX);
		NewCookie secondTransaction = cookie(secondStart, "", OidcWebLinkConfiguration.DEFAULT_TRANSACTION_COOKIE_PREFIX);
		assertNotEquals(firstTransaction.getName(), secondTransaction.getName());

		Response secondCallback = resource.callback(new Cookie[] {
				new Cookie(secondTransaction.getName(), secondTransaction.getValue())
		}, callbackParameters(client.states.get(1), "subject-2"));
		Response firstCallback = resource.callback(new Cookie[] {
				new Cookie(firstTransaction.getName(), firstTransaction.getValue())
		}, callbackParameters(client.states.get(0), "subject-1"));
		NewCookie secondStage = cookie(secondCallback, "", OidcWebLinkConfiguration.DEFAULT_CONFIRMATION_COOKIE_PREFIX);
		NewCookie firstStage = cookie(firstCallback, "", OidcWebLinkConfiguration.DEFAULT_CONFIRMATION_COOKIE_PREFIX);
		assertEquals(2,
				JsonParser.parseString(resource.pending(null, headers).getEntity().toString()).getAsJsonArray().size());

		application.currentSession = new OidcWebLinkSession("another-user", "another-session",
				Instant.now().plus(Duration.ofMinutes(10)));
		String firstStageId = stageId(firstStage);
		String secondStageId = stageId(secondStage);
		assertEquals(409, assertThrows(WebApplicationException.class, () -> resource.confirm(new Cookie[] {
				new Cookie(firstStage.getName(), firstStage.getValue())
		}, null, headers, confirmBody(firstStageId))).getResponse().getStatus());
		assertEquals(0, application.confirmations);

		application.currentSession = TestApplication.ORIGINAL_SESSION;
		assertEquals(204, resource.confirm(new Cookie[] {
				new Cookie(secondStage.getName(), secondStage.getValue())
		}, null, headers, confirmBody(secondStageId)).getStatus());
		assertEquals(204, resource.confirm(new Cookie[] {
				new Cookie(firstStage.getName(), firstStage.getValue())
		}, null, headers, confirmBody(firstStageId)).getStatus());
		assertEquals(List.of(new OidcWebIdentityBinding("https://idp.example", "subject-2"),
				new OidcWebIdentityBinding("https://idp.example", "subject-1")), application.bindings);
	}

	@Test
	void rejectsBadOriginsUnknownProvidersDuplicateCallbackValuesAndProviderFailures() {
		TestClient client = new TestClient(Clock.systemUTC());
		TestApplication application = new TestApplication();
		OidcWebLinkResource resource = resource(CONFIGURATION, client, application, Clock.systemUTC());
		assertEquals(403, assertThrows(WebApplicationException.class,
				() -> resource.start(null, new TestHeaders("https://evil.example"), startBody("provider-a", "local-password")))
				.getResponse().getStatus());
		assertEquals(400, assertThrows(WebApplicationException.class,
				() -> resource.start(null, new TestHeaders(ORIGIN), startBody("https://attacker.example", "local-password")))
				.getResponse().getStatus());
		assertEquals(0, application.startCalls);

		Response start = resource.start(null, new TestHeaders(ORIGIN), startBody("provider-a", "local-password"));
		NewCookie transactionCookie = cookie(start, "", OidcWebLinkConfiguration.DEFAULT_TRANSACTION_COOKIE_PREFIX);
		MultivaluedMap<String, String> duplicateState = callbackParameters(client.lastState, "subject-1");
		duplicateState.add("state", client.lastState);
		Response malformed = resource.callback(new Cookie[] {
				new Cookie(transactionCookie.getName(), transactionCookie.getValue())
		}, duplicateState);
		assertEquals(CONFIGURATION.confirmationUri(), malformed.getLocation());

		Response duplicateCookie = resource.callback(new Cookie[] {
				new Cookie(transactionCookie.getName(), transactionCookie.getValue()),
				new Cookie(transactionCookie.getName(), transactionCookie.getValue())
		}, callbackParameters(client.lastState, "subject-1"));
		assertEquals(CONFIGURATION.confirmationUri(), duplicateCookie.getLocation());

		client.failExchange = true;
		Response failed = resource.callback(new Cookie[] {
				new Cookie(transactionCookie.getName(), transactionCookie.getValue())
		}, callbackParameters(client.lastState, "subject-1"));
		assertEquals(CONFIGURATION.confirmationUri(), failed.getLocation());
		assertEquals(0, application.confirmations);
		assertEquals("[]", resource.pending(null, new TestHeaders(ORIGIN)).getEntity().toString(),
				"Provider failures must not leave staged identities");
	}

	@Test
	void transactionAndStageRetentionAreBoundedByConfiguredLifetime() {
		MutableClock clock = new MutableClock(Instant.parse("2026-01-01T00:00:00Z"));
		OidcWebLinkConfiguration shortConfiguration = new OidcWebLinkConfiguration(
				URI.create(ORIGIN + "/api/v1/strolch/oidc/link/callback"), URI.create(ORIGIN + "/account/link"),
				OidcWebLinkConfiguration.DEFAULT_TRANSACTION_COOKIE_PREFIX,
				OidcWebLinkConfiguration.DEFAULT_CONFIRMATION_COOKIE_PREFIX, true, false, Duration.ofSeconds(1), 2);
		TestClient client = new TestClient(clock);
		TestApplication application = new TestApplication(clock);
		OidcWebLinkResource resource = resource(shortConfiguration, client, application, clock);
		Response start = resource.start(null, new TestHeaders(ORIGIN), startBody("provider-a", "local-password"));
		NewCookie transactionCookie = cookie(start, "", OidcWebLinkConfiguration.DEFAULT_TRANSACTION_COOKIE_PREFIX);
		clock.advance(Duration.ofSeconds(1));
		Response expired = resource.callback(new Cookie[] {
				new Cookie(transactionCookie.getName(), transactionCookie.getValue())
		}, callbackParameters(client.lastState, "subject-1"));
		assertEquals(shortConfiguration.confirmationUri(), expired.getLocation());
		assertEquals("[]", resource.pending(null, new TestHeaders(ORIGIN)).getEntity().toString());
	}

	private static OidcWebLinkResource resource(OidcWebLinkConfiguration configuration, TestClient client,
			TestApplication application, Clock clock) {
		return new OidcWebLinkResource(configuration, Map.of("provider-a", () -> client), application, clock);
	}

	private static JsonObject startBody(String providerId, String password) {
		JsonObject body = new JsonObject();
		body.addProperty("providerId", providerId);
		body.addProperty("password", password);
		return body;
	}

	private static JsonObject confirmBody(String stageId) {
		JsonObject body = new JsonObject();
		body.addProperty("stageId", stageId);
		body.addProperty("confirm", true);
		return body;
	}

	private static JsonObject unlinkBody(String issuer, String subject, String password) {
		JsonObject body = new JsonObject();
		body.addProperty("issuer", issuer);
		body.addProperty("subject", subject);
		body.addProperty("password", password);
		return body;
	}

	private static MultivaluedMap<String, String> callbackParameters(String state, String code) {
		MultivaluedMap<String, String> parameters = new MultivaluedHashMap<>();
		parameters.add("state", state);
		parameters.add("code", code);
		return parameters;
	}

	private static NewCookie cookie(Response response, String name, String prefix) {
		return response.getCookies().values().stream()
				.filter(cookie -> name.isEmpty() ? cookie.getName().startsWith(prefix + "_") : cookie.getName().equals(name))
				.findFirst().orElseThrow();
	}

	private static String stageId(NewCookie stageCookie) {
		return stageCookie.getName()
				.substring(OidcWebLinkConfiguration.DEFAULT_CONFIRMATION_COOKIE_PREFIX.length() + 1);
	}

	private record TestTransaction(String state, Instant expiresAt) implements OidcWebTransaction {
		@Override
		public java.net.URI authorizationUri() {
			return URI.create("https://idp.example/authorize");
		}
	}

	private static final class TestClient implements OidcWebClient {
		private final Clock clock;
		private final List<String> states = new ArrayList<>();
		private int authorizationCount;
		private String lastState;
		private boolean failExchange;

		private TestClient(Clock clock) {
			this.clock = clock;
		}

		@Override
		public OidcWebTransaction beginAuthorization() {
			this.lastState = "state-" + ++this.authorizationCount;
			this.states.add(this.lastState);
			return new TestTransaction(this.lastState, this.clock.instant().plus(Duration.ofMinutes(10)));
		}

		@Override
		public li.strolch.oidc.VerifiedOidcIdentity exchangeAuthorizationResponse(OidcWebTransaction transaction,
				String callbackState, String authorizationCode) throws OidcException {
			if (this.failExchange)
				throw new OidcException("provider failure");
			if (!(transaction instanceof TestTransaction))
				throw new OidcException("provider transaction wrapper was not removed");
			if (!transaction.state().equals(callbackState))
				throw new OidcException("state mismatch");
			return VerifiedOidcIdentityFixture.create("https://idp.example", authorizationCode);
		}
	}

	private static final class TestApplication implements OidcWebLinkApplication {
		private static final OidcWebLinkSession ORIGINAL_SESSION = new OidcWebLinkSession("local-user", "session-1",
				Instant.now().plus(Duration.ofMinutes(10)));
		private OidcWebLinkSession currentSession;
		private final Clock clock;
		private final List<OidcWebIdentityBinding> bindings = new ArrayList<>();
		private int startCalls;
		private int confirmations;
		private char[] lastPassword;
		private boolean rejectConfirmation;

		private TestApplication() {
			this(Clock.systemUTC());
		}

		private TestApplication(Clock clock) {
			this.clock = clock;
			this.currentSession = new OidcWebLinkSession(ORIGINAL_SESSION.userId(), ORIGINAL_SESSION.sessionId(),
					this.clock.instant().plus(Duration.ofMinutes(10)));
		}

		@Override
		public OidcWebLinkSession beginLink(HttpServletRequest request, HttpHeaders headers, String providerId,
				char[] password) {
			this.startCalls++;
			this.lastPassword = password;
			if (!"provider-a".equals(providerId) || !"local-password".equals(new String(password)))
				throw new IllegalStateException("local proof rejected");
			return this.currentSession;
		}

		@Override
		public OidcWebLinkSession currentLinkSession(HttpServletRequest request, HttpHeaders headers) {
			return this.currentSession;
		}

		@Override
		public void confirmLink(HttpServletRequest request, HttpHeaders headers, OidcWebLinkSession initiatingSession,
				li.strolch.oidc.VerifiedOidcIdentity identity) {
			if (this.rejectConfirmation || !sameSession(this.currentSession, initiatingSession))
				throw new IllegalStateException("confirmation denied");
			this.confirmations++;
			this.bindings.add(new OidcWebIdentityBinding(identity.issuer(), identity.subject()));
		}

		@Override
		public List<OidcWebIdentityBinding> listLinkedIdentities(HttpServletRequest request, HttpHeaders headers) {
			return List.copyOf(this.bindings);
		}

		@Override
		public void unlinkIdentity(HttpServletRequest request, HttpHeaders headers, OidcWebIdentityBinding binding,
				char[] password) {
			this.lastPassword = password;
			if (!"local-password".equals(new String(password)) || !this.bindings.remove(binding))
				throw new IllegalStateException("unlink denied");
		}

		private static boolean sameSession(OidcWebLinkSession left, OidcWebLinkSession right) {
			return left.userId().equals(right.userId()) && left.sessionId().equals(right.sessionId());
		}
	}

	private static final class TestHeaders implements HttpHeaders {
		private final MultivaluedMap<String, String> headers = new MultivaluedHashMap<>();

		private TestHeaders(String origin) {
			this.headers.add("Origin", origin);
		}

		@Override
		public List<String> getRequestHeader(String name) {
			return this.headers.get(name);
		}

		@Override
		public String getHeaderString(String name) {
			List<String> values = this.headers.get(name);
			return values == null ? null : String.join(", ", values);
		}

		@Override
		public boolean containsHeaderString(String name, String value, Predicate<String> predicate) {
			List<String> values = this.headers.get(name);
			return values != null && values.stream().anyMatch(predicate);
		}

		@Override
		public MultivaluedMap<String, String> getRequestHeaders() {
			return this.headers;
		}

		@Override
		public List<MediaType> getAcceptableMediaTypes() {
			return List.of(MediaType.APPLICATION_JSON_TYPE);
		}

		@Override
		public List<Locale> getAcceptableLanguages() {
			return List.of(Locale.ROOT);
		}

		@Override
		public MediaType getMediaType() {
			return MediaType.APPLICATION_JSON_TYPE;
		}

		@Override
		public Locale getLanguage() {
			return Locale.ROOT;
		}

		@Override
		public Map<String, jakarta.ws.rs.core.Cookie> getCookies() {
			return Map.of();
		}

		@Override
		public Date getDate() {
			return null;
		}

		@Override
		public int getLength() {
			return -1;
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