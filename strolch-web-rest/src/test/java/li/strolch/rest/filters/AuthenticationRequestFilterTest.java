/*
 * Copyright (c) 2013-2025 Robert von Burg <eitch@eitchnet.ch>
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
package li.strolch.rest.filters;

import jakarta.ws.rs.core.Response;
import jakarta.ws.rs.core.SecurityContext;
import li.strolch.exception.StrolchNotAuthenticatedException;
import li.strolch.privilege.base.PrivilegeException;
import li.strolch.privilege.model.Certificate;
import li.strolch.privilege.model.PrivilegeContext;
import li.strolch.privilege.model.Usage;
import li.strolch.privilege.model.UserState;
import li.strolch.privilege.model.internal.PasswordCrypt;
import li.strolch.runtime.sessions.StrolchSessionHandler;
import li.strolch.runtime.sessions.UserSession;
import org.glassfish.jersey.internal.MapPropertiesDelegate;
import org.glassfish.jersey.server.ContainerRequest;
import org.junit.jupiter.api.Test;

import java.net.URI;
import java.security.Principal;
import java.time.ZonedDateTime;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.Set;

import static li.strolch.rest.StrolchRestfulConstants.STROLCH_CERTIFICATE;
import static li.strolch.rest.StrolchRestfulConstants.STROLCH_REQUEST_SOURCE;
import static org.junit.jupiter.api.Assertions.*;

public class AuthenticationRequestFilterTest {

	private static final String UUID_PREFIX = "e25e6400-8dcb-471b-a1f7-453d9b540352";
	private static final String PAT = UUID_PREFIX + ":token-value";
	private static final String SESSION_TOKEN = "session-" + UUID_PREFIX + ":session-secret";
	private static final String REMOTE_IP = "127.0.0.1";

	@Test
	public void onlyStrolchPrefixedOidcBrowserRoutesAreUnauthenticated() {
		TestFilter filter = new TestFilter(new TestSessionHandler());
		Set<String> paths = filter.unsecuredPaths();

		assertTrue(paths.contains("strolch/oidc/login"));
		assertTrue(paths.contains("strolch/oidc/callback"));
		assertTrue(paths.contains("strolch/oidc/link/callback"));
		assertFalse(paths.contains("strolch/oidc/link/start"));
		assertFalse(paths.contains("strolch/oidc/link/confirm"));
		assertFalse(paths.contains("oidc/login"));
		assertFalse(paths.contains("oidc/callback"));
		assertFalse(paths.contains("oidc/config"));
	}

	@Test
	public void shouldAuthenticatePersonalAccessTokenWithoutValidatingSession() {
		TestSessionHandler sessionHandler = new TestSessionHandler();
		TestFilter filter = new TestFilter(sessionHandler);
		ContainerRequest request = newRequest();

		Optional<Certificate> result = filter.validate(request, PAT);

		assertEquals(Optional.of(sessionHandler.certificate), result);
		assertEquals(0, sessionHandler.validateCalls);
		assertEquals(1, sessionHandler.authenticatePersonalAccessTokenCalls);
		assertEquals(0, sessionHandler.isSessionKnownCalls);
		assertEquals(PAT, sessionHandler.authenticatedToken);
		assertSame(sessionHandler.certificate, request.getProperty(STROLCH_CERTIFICATE));
		assertEquals(REMOTE_IP, request.getProperty(STROLCH_REQUEST_SOURCE));
	}

	@Test
	public void shouldRejectInvalidPersonalAccessTokenWithoutValidatingSession() {
		TestSessionHandler sessionHandler = new TestSessionHandler();
		sessionHandler.rejectPersonalAccessToken = true;
		TestFilter filter = new TestFilter(sessionHandler);
		ContainerRequest request = newRequest();

		Optional<Certificate> result = filter.validate(request, PAT);

		assertFalse(result.isPresent());
		assertEquals(0, sessionHandler.validateCalls);
		assertEquals(1, sessionHandler.authenticatePersonalAccessTokenCalls);
		assertEquals(0, sessionHandler.isSessionKnownCalls);
		assertEquals(Response.Status.UNAUTHORIZED.getStatusCode(), request.getAbortResponse().getStatus());
	}

	@Test
	public void shouldValidateOrdinarySession() {
		TestSessionHandler sessionHandler = new TestSessionHandler();
		TestFilter filter = new TestFilter(sessionHandler);
		ContainerRequest request = newRequest();

		Optional<Certificate> result = filter.validate(request, "regular-session");

		assertEquals(Optional.of(sessionHandler.certificate), result);
		assertEquals(1, sessionHandler.validateCalls);
		assertEquals(0, sessionHandler.authenticatePersonalAccessTokenCalls);
	}

	@Test
	public void shouldValidateColonContainingSessionWithNonUuidPrefix() {
		TestSessionHandler sessionHandler = new TestSessionHandler();
		TestFilter filter = new TestFilter(sessionHandler);
		ContainerRequest request = newRequest();

		Optional<Certificate> result = filter.validate(request, "legacy:session");

		assertEquals(Optional.of(sessionHandler.certificate), result);
		assertEquals(1, sessionHandler.validateCalls);
		assertEquals(0, sessionHandler.authenticatePersonalAccessTokenCalls);
	}

	@Test
	public void shouldValidateMarkedSessionWithoutSessionCacheEntry() {
		TestSessionHandler sessionHandler = new TestSessionHandler();
		TestFilter filter = new TestFilter(sessionHandler);
		ContainerRequest request = newRequest();

		Optional<Certificate> result = filter.validate(request, SESSION_TOKEN);

		assertEquals(Optional.of(sessionHandler.certificate), result);
		assertEquals(1, sessionHandler.validateCalls);
		assertEquals(0, sessionHandler.authenticatePersonalAccessTokenCalls);
		assertEquals(0, sessionHandler.isSessionKnownCalls);
	}

	@Test
	public void shouldAuthenticatePersonalAccessTokenViaBearerWithoutCheckingSessionCache() {
		TestSessionHandler sessionHandler = new TestSessionHandler();
		sessionHandler.sessionKnown = true;
		TestFilter filter = new TestFilter(sessionHandler);
		ContainerRequest request = newRequest();

		Optional<Certificate> result = filter.authenticateBearer(request, "Bearer " + PAT);

		assertEquals(Optional.of(sessionHandler.certificate), result);
		assertEquals(0, sessionHandler.validateCalls);
		assertEquals(1, sessionHandler.authenticatePersonalAccessTokenCalls);
		assertEquals(0, sessionHandler.isSessionKnownCalls);
	}

	@Test
	public void shouldValidateMarkedSessionViaBearerWithoutSessionCacheEntry() {
		TestSessionHandler sessionHandler = new TestSessionHandler();
		TestFilter filter = new TestFilter(sessionHandler);
		ContainerRequest request = newRequest();

		Optional<Certificate> result = filter.authenticateBearer(request, "Bearer " + SESSION_TOKEN);

		assertEquals(Optional.of(sessionHandler.certificate), result);
		assertEquals(1, sessionHandler.validateCalls);
		assertEquals(0, sessionHandler.authenticatePersonalAccessTokenCalls);
		assertEquals(0, sessionHandler.isSessionKnownCalls);
	}

	@Test
	public void shouldValidateMarkedSessionFromAuthorizationHeaderWithoutSessionCacheEntry() {
		TestSessionHandler sessionHandler = new TestSessionHandler();
		TestFilter filter = new TestFilter(sessionHandler);
		ContainerRequest request = newRequest();
		request.getHeaders().putSingle("Authorization", SESSION_TOKEN);

		Optional<Certificate> result = filter.setCertificateIfAvailable(request);

		assertEquals(Optional.of(sessionHandler.certificate), result);
		assertEquals(1, sessionHandler.validateCalls);
		assertEquals(0, sessionHandler.authenticatePersonalAccessTokenCalls);
		assertEquals(0, sessionHandler.isSessionKnownCalls);
	}

	private static ContainerRequest newRequest() {
		URI baseUri = URI.create("http://localhost/");
		URI requestUri = URI.create("http://localhost/strolch/test");
		SecurityContext securityContext = new SecurityContext() {
			@Override
			public Principal getUserPrincipal() {
				return null;
			}

			@Override
			public boolean isUserInRole(String role) {
				return false;
			}

			@Override
			public boolean isSecure() {
				return false;
			}

			@Override
			public String getAuthenticationScheme() {
				return null;
			}
		};
		return new ContainerRequest(baseUri, requestUri, "GET", securityContext, new MapPropertiesDelegate(), null);
	}

	private static class TestFilter extends AuthenticationRequestFilter {
		private final StrolchSessionHandler sessionHandler;

		private TestFilter(StrolchSessionHandler sessionHandler) {
			this.sessionHandler = sessionHandler;
		}

		@Override
		protected StrolchSessionHandler getSessionHandler() {
			return this.sessionHandler;
		}

		private Optional<Certificate> validate(ContainerRequest request, String sessionId) {
			return validateCertificate(request, sessionId, REMOTE_IP);
		}

		private Optional<Certificate> authenticateBearer(ContainerRequest request, String authorization) {
			return authenticateBearer(request, authorization, REMOTE_IP);
		}

		private Optional<Certificate> setCertificateIfAvailable(ContainerRequest request) {
			return setCertificateIfAvailable(request, REMOTE_IP);
		}

		private Set<String> unsecuredPaths() {
			return getUnsecuredPaths();
		}
	}

	private static class TestSessionHandler implements StrolchSessionHandler {
		private final Certificate certificate = new Certificate(Usage.SINGLE, "session-id", "user-id", "username", "",
				"", UserState.ENABLED, new PasswordCrypt(new byte[0], new byte[0], "none", 1, 1), null, REMOTE_IP,
				ZonedDateTime.now(), false, Locale.ROOT, Set.of(), Set.of(), Map.of());
		private int validateCalls;
		private int authenticatePersonalAccessTokenCalls;
		private int isSessionKnownCalls;
		private boolean rejectPersonalAccessToken;
		private boolean sessionKnown;
		private String authenticatedToken;

		@Override
		public void refreshSessions() {
			throw new UnsupportedOperationException();
		}

		@Override
		public int getSessionTtlMinutes() {
			throw new UnsupportedOperationException();
		}

		@Override
		public int getSessionMaxKeepAliveMinutes() {
			throw new UnsupportedOperationException();
		}

		@Override
		public boolean isRefreshAllowed() {
			throw new UnsupportedOperationException();
		}

		@Override
		public Certificate authenticate(String username, char[] password, String source, Usage usage, boolean keepAlive) {
			throw new UnsupportedOperationException();
		}

		@Override
		public Certificate authenticatePersonalAccessToken(String token, String source) {
			this.authenticatePersonalAccessTokenCalls++;
			this.authenticatedToken = token;
			if (this.rejectPersonalAccessToken)
				throw new IllegalArgumentException("Invalid personal access token");
			return this.certificate;
		}

		@Override
		public Certificate authenticateSingleSignOn(Object data) {
			throw new UnsupportedOperationException();
		}

		@Override
		public Certificate authenticateSingleSignOn(Object data, String source) {
			throw new UnsupportedOperationException();
		}

		@Override
		public Certificate refreshSession(Certificate certificate, String source) {
			throw new UnsupportedOperationException();
		}

		@Override
		public boolean isSessionKnown(String authToken) {
			this.isSessionKnownCalls++;
			return this.sessionKnown;
		}

		@Override
		public Certificate validate(String authToken) throws StrolchNotAuthenticatedException {
			throw new UnsupportedOperationException();
		}

		@Override
		public Certificate validate(String authToken, String source) throws StrolchNotAuthenticatedException {
			this.validateCalls++;
			if (authToken.equals(PAT))
				throw new IllegalArgumentException("Not a session ID");
			return this.certificate;
		}

		@Override
		public PrivilegeContext validate(Certificate certificate) throws StrolchNotAuthenticatedException {
			throw new UnsupportedOperationException();
		}

		@Override
		public PrivilegeContext validate(Certificate certificate, String source)
				throws StrolchNotAuthenticatedException {
			throw new UnsupportedOperationException();
		}

		@Override
		public List<UserSession> getSessions(Certificate certificate, String source) {
			throw new UnsupportedOperationException();
		}

		@Override
		public UserSession getSession(Certificate certificate, String source, String sessionId)
				throws PrivilegeException {
			throw new UnsupportedOperationException();
		}

		@Override
		public void invalidate(Certificate certificate) {
			throw new UnsupportedOperationException();
		}

		@Override
		public void invalidate(Certificate certificate, String sessionId) {
			throw new UnsupportedOperationException();
		}

		@Override
		public void setSessionLocale(Certificate certificate, String sessionId, Locale locale) {
			throw new UnsupportedOperationException();
		}

		@Override
		public void initiateChallengeFor(Usage usage, String username) {
			throw new UnsupportedOperationException();
		}

		@Override
		public void initiateChallengeFor(Usage usage, String username, String source) {
			throw new UnsupportedOperationException();
		}

		@Override
		public Certificate validateChallenge(String username, String challenge) throws PrivilegeException {
			throw new UnsupportedOperationException();
		}

		@Override
		public Certificate validateChallenge(String username, String challenge, String source)
				throws PrivilegeException {
			throw new UnsupportedOperationException();
		}
	}
}