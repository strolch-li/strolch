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

import jakarta.servlet.http.Cookie;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.ws.rs.WebApplicationException;
import jakarta.ws.rs.core.HttpHeaders;
import jakarta.ws.rs.core.MultivaluedHashMap;
import jakarta.ws.rs.core.MultivaluedMap;
import jakarta.ws.rs.core.NewCookie;
import jakarta.ws.rs.core.Response;
import jakarta.ws.rs.core.UriInfo;
import li.strolch.oidc.web.OidcWebApplication;
import li.strolch.oidc.web.OidcWebClient;
import li.strolch.oidc.web.OidcWebConfiguration;
import li.strolch.oidc.web.OidcWebLoginResult;
import li.strolch.oidc.web.OidcWebResource;
import li.strolch.oidc.web.OidcWebTransaction;
import org.junit.jupiter.api.Test;

import java.lang.reflect.Proxy;
import java.net.URI;
import java.time.Instant;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class OidcWebResourceTest {
	private static final URI CALLBACK = URI.create("https://intruvia.example.org/api/v1/strolch/oidc/callback");

	@Test
	void verifiesBrowserBindingAndIssuesOnlyTheApplicationAuthorizedCookie() {
		var client = new TestClient();
		var application = new TestApplication(OidcWebLoginResult.authorized(new NewCookie.Builder("ViewerSession")
				.value("viewer-secret")
				.httpOnly(true)
				.secure(true)
				.sameSite(NewCookie.SameSite.STRICT)
				.build()));
		var resource = resource(client, application, configuration(CALLBACK));
		Response initiation = resource.login(request(null), headers(Map.of("Origin", List.of("https://intruvia.example.org"))));
		String binding = initiation.getCookies().get(OidcWebConfiguration.DEFAULT_TRANSACTION_COOKIE).getValue();

		assertEquals(200, initiation.getStatus());
		assertTrue(initiation.getEntity().toString().contains("https://idp.example/authorize"));
		NewCookie transactionCookie = initiation.getCookies().get(OidcWebConfiguration.DEFAULT_TRANSACTION_COOKIE);
		assertTrue(transactionCookie.isHttpOnly());
		assertTrue(transactionCookie.isSecure());
		assertEquals(NewCookie.SameSite.LAX, transactionCookie.getSameSite());
		assertEquals("/api/v1/strolch/oidc/callback", transactionCookie.getPath());
		assertTrue(application.loginValidated);
		assertEquals(0, initiation.getCookies().get("ViewerSession").getMaxAge());

		Response callback = resource.callback(request(new Cookie[] {
				new Cookie(OidcWebConfiguration.DEFAULT_TRANSACTION_COOKIE, binding)
		}), uri(query("state", "state-value", "code", "authorization-code")));

		assertEquals(303, callback.getStatus());
		assertEquals(URI.create("https://intruvia.example.org/"), callback.getLocation());
		assertEquals(1, client.exchanges.get());
		assertEquals(1, application.authentications.get());
		assertEquals("subject", application.identity.subject());
		assertEquals("viewer-secret", callback.getCookies().get("ViewerSession").getValue());
		assertEquals(0, callback.getCookies().get(OidcWebConfiguration.DEFAULT_TRANSACTION_COOKIE).getMaxAge());

		Response replay = resource.callback(request(new Cookie[] {
				new Cookie(OidcWebConfiguration.DEFAULT_TRANSACTION_COOKIE, binding)
		}), uri(query("state", "state-value", "code", "authorization-code")));
		assertEquals(URI.create("https://intruvia.example.org/#sso-failed"), replay.getLocation());
		assertTrue(replay.getCookies().isEmpty());
		assertEquals(1, application.authentications.get());
	}

	@Test
	void pendingOutcomeNeverSetsAnApplicationSessionCookie() {
		var client = new TestClient();
		var application = new TestApplication(OidcWebLoginResult.pending());
		var resource = resource(client, application, configuration(CALLBACK));
		var initiation = resource.login(request(null), headers(Map.of("Origin", List.of("https://intruvia.example.org"))));
		String binding = initiation.getCookies().get(OidcWebConfiguration.DEFAULT_TRANSACTION_COOKIE).getValue();

		var callback = resource.callback(request(new Cookie[] {
				new Cookie(OidcWebConfiguration.DEFAULT_TRANSACTION_COOKIE, binding)
		}), uri(query("state", "state-value", "code", "authorization-code")));

		assertEquals(URI.create("https://intruvia.example.org/#sso-pending"), callback.getLocation());
		assertFalse(callback.getCookies().containsKey("ViewerSession"));
	}

	@Test
	void invalidOriginAndDuplicateBrowserCookiesFailClosed() {
		var client = new TestClient();
		var application = new TestApplication(OidcWebLoginResult.pending());
		var resource = resource(client, application, configuration(CALLBACK));
		WebApplicationException crossSite = assertThrows(WebApplicationException.class,
				() -> resource.login(request(null), headers(Map.of("Origin", List.of("https://evil.example")))));
		assertEquals(403, crossSite.getResponse().getStatus());
		assertFalse(application.loginValidated);

		var initiation = resource.login(request(null), headers(Map.of("Origin", List.of("https://intruvia.example.org"))));
		String binding = initiation.getCookies().get(OidcWebConfiguration.DEFAULT_TRANSACTION_COOKIE).getValue();
		var callback = resource.callback(request(new Cookie[] {
				new Cookie(OidcWebConfiguration.DEFAULT_TRANSACTION_COOKIE, binding),
				new Cookie(OidcWebConfiguration.DEFAULT_TRANSACTION_COOKIE, binding)
		}), uri(query("state", "state-value", "code", "authorization-code")));
		assertEquals(URI.create("https://intruvia.example.org/#sso-failed"), callback.getLocation());
		assertEquals(0, client.exchanges.get());
	}

	@Test
	void providerErrorsAreConsumedWithoutCallingApplicationAuthorization() {
		var client = new TestClient();
		var application = new TestApplication(OidcWebLoginResult.denied());
		var resource = resource(client, application, configuration(CALLBACK));
		var initiation = resource.login(request(null), headers(Map.of("Origin", List.of("https://intruvia.example.org"))));
		String binding = initiation.getCookies().get(OidcWebConfiguration.DEFAULT_TRANSACTION_COOKIE).getValue();
		var parameters = new MultivaluedHashMap<String, String>();
		parameters.add("state", "state-value");
		parameters.add("error", "access_denied");
		parameters.add("error_description", "contains-sensitive-provider-detail");

		var callback = resource.callback(request(new Cookie[] {
				new Cookie(OidcWebConfiguration.DEFAULT_TRANSACTION_COOKIE, binding)
		}), uri(parameters));

		assertEquals(URI.create("https://intruvia.example.org/#sso-failed"), callback.getLocation());
		assertEquals(0, client.exchanges.get());
		assertEquals(0, application.authentications.get());
	}

	@Test
	void configurationRejectsOpenRedirectsAndUnapprovedHttp() {
		assertThrows(IllegalArgumentException.class, () -> configuration(
				URI.create("http://idp.example/api/v1/strolch/oidc/callback")));
		assertThrows(IllegalArgumentException.class, () -> new OidcWebConfiguration(CALLBACK,
				URI.create("https://evil.example/"), URI.create("https://intruvia.example.org/#sso-pending"),
				URI.create("https://intruvia.example.org/#sso-denied"),
				URI.create("https://intruvia.example.org/#sso-failed"), false));
		var loopback = new OidcWebConfiguration(URI.create("http://localhost:8080/api/v1/strolch/oidc/callback"),
				URI.create("http://localhost:8080/"), URI.create("http://localhost:8080/#sso-pending"),
				URI.create("http://localhost:8080/#sso-denied"), URI.create("http://localhost:8080/#sso-failed"),
				true);
		assertFalse(loopback.transactionCookie("binding", false).isSecure());
	}

	private static OidcWebResource resource(TestClient client, TestApplication application,
			OidcWebConfiguration configuration) {
		return new OidcWebResource(configuration, () -> client, application);
	}

	private static OidcWebConfiguration configuration(URI callback) {
		String origin = callback.getScheme() + "://" + callback.getAuthority();
		return new OidcWebConfiguration(callback, URI.create(origin + "/"), URI.create(origin + "/#sso-pending"),
				URI.create(origin + "/#sso-denied"), URI.create(origin + "/#sso-failed"),
				"https".equals(callback.getScheme()));
	}

	private static HttpHeaders headers(Map<String, List<String>> values) {
		return proxy(HttpHeaders.class, (method, args) -> {
			if (method.equals("getRequestHeader"))
				return values.get(args[0]);
			return null;
		});
	}

	private static HttpServletRequest request(Cookie[] cookies) {
		return proxy(HttpServletRequest.class, (method, args) -> method.equals("getCookies") ? cookies : null);
	}

	private static UriInfo uri(MultivaluedMap<String, String> parameters) {
		return proxy(UriInfo.class, (method, args) -> method.equals("getQueryParameters") ? parameters : null);
	}

	private static MultivaluedMap<String, String> query(String stateName, String state, String codeName, String code) {
		var parameters = new MultivaluedHashMap<String, String>();
		parameters.add(stateName, state);
		parameters.add(codeName, code);
		return parameters;
	}

	private static <T> T proxy(Class<T> type, Invocation invocation) {
		return type.cast(Proxy.newProxyInstance(type.getClassLoader(), new Class<?>[] {type}, (proxy, method, args) -> {
			if (method.getDeclaringClass() == Object.class)
				return switch (method.getName()) {
					case "toString" -> type.getSimpleName() + " test proxy";
					case "hashCode" -> System.identityHashCode(proxy);
					case "equals" -> proxy == args[0];
					default -> null;
				};
			return invocation.invoke(method.getName(), args);
		}));
	}

	@FunctionalInterface
	private interface Invocation {
		Object invoke(String method, Object[] args);
	}

	private static final class TestClient implements OidcWebClient {
		private final AtomicInteger exchanges = new AtomicInteger();

		@Override
		public OidcWebTransaction beginAuthorization() {
			return new TestTransaction("state-value");
		}

		@Override
		public VerifiedOidcIdentity exchangeAuthorizationResponse(OidcWebTransaction transaction, String state,
				String authorizationCode) {
			this.exchanges.incrementAndGet();
			assertEquals("state-value", state);
			assertEquals("authorization-code", authorizationCode);
			return new VerifiedOidcIdentity("https://idp.example", "subject", Map.of("sub", "subject"));
		}
	}

	private record TestTransaction(String state) implements OidcWebTransaction {
		@Override
		public URI authorizationUri() {
			return URI.create("https://idp.example/authorize");
		}

		@Override
		public Instant expiresAt() {
			return Instant.now().plusSeconds(300);
		}
	}

	private static final class TestApplication implements OidcWebApplication {
		private final OidcWebLoginResult result;
		private final AtomicInteger authentications = new AtomicInteger();
		private boolean loginValidated;
		private VerifiedOidcIdentity identity;

		private TestApplication(OidcWebLoginResult result) {
			this.result = result;
		}

		@Override
		public NewCookie validateLoginRequest(HttpServletRequest request, HttpHeaders headers) {
			this.loginValidated = true;
			return new NewCookie.Builder("ViewerSession").value("").maxAge(0).build();
		}

		@Override
		public OidcWebLoginResult authenticate(VerifiedOidcIdentity identity, HttpServletRequest request) {
			this.authentications.incrementAndGet();
			this.identity = identity;
			return this.result;
		}
	}
}