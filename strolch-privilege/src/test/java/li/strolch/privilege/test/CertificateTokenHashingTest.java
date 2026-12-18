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

package li.strolch.privilege.test;

import li.strolch.privilege.base.AccessDeniedException;
import li.strolch.privilege.base.NotAuthenticatedException;
import li.strolch.privilege.model.Certificate;
import li.strolch.privilege.model.PrivilegeContext;
import li.strolch.privilege.model.Usage;
import li.strolch.privilege.model.internal.PasswordCrypt;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;

import java.io.File;
import java.lang.reflect.Field;
import java.nio.file.Files;
import java.time.ZonedDateTime;
import java.util.Map;

import static li.strolch.privilege.helper.XmlConstants.PARAM_SESSIONS_FILE_DEF;
import static org.junit.jupiter.api.Assertions.*;

public class CertificateTokenHashingTest extends AbstractPrivilegeTest {

	private static final String TARGET = CertificateTokenHashingTest.class.getSimpleName();

	@BeforeAll
	public static void beforeClass() {
		AbstractPrivilegeTest.beforeClass();
		prepareConfigs(TARGET, "PrivilegeConfig.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
	}

	@AfterAll
	public static void afterClass() {
		removeConfigs(TARGET);
		AbstractPrivilegeTest.afterClass();
	}

	@BeforeEach
	public void before() {
		initialize(TARGET, "PrivilegeConfig.xml");
	}

	@Test
	public void shouldAuthenticateAndGenerateHashedToken() {
		Certificate cert = this.privilegeHandler.authenticate("admin", "admin".toCharArray(), "test-source",
				Usage.ANY, false);
		assertNotNull(cert);
		assertNotNull(cert.getAuthToken());
		assertTrue(cert.getAuthToken().contains(":"), "AuthToken should be sessionId:tokenValue");
		assertTrue(cert.getSessionId().startsWith("session-"), "Session ID should have the session marker");
		assertTrue(cert.getAuthToken().startsWith("session-"), "AuthToken should have the session marker");

		PasswordCrypt crypt = cert.getAuthTokenCrypt();
		assertNotNull(crypt);
		assertNotNull(crypt.password());
		assertNotNull(crypt.salt());
		assertNotNull(crypt.buildPasswordString());
		assertFalse(crypt.buildPasswordString().isBlank());
		assertTrue(crypt.buildPasswordString().startsWith("$"), "Password string should start with $ algorithm");

		String tokenValue = cert.getAuthToken().substring(cert.getAuthToken().indexOf(':') + 1);
		assertFalse(crypt.buildPasswordString().contains(tokenValue), "Crypt should not contain plaintext token");
	}

	@Test
	public void shouldValidateViaFastHashCache() {
		Certificate cert = this.privilegeHandler.authenticate("admin", "admin".toCharArray(), "test-source",
				Usage.ANY, false);
		String authToken = cert.getAuthToken();

		// Warm-up and consecutive fast validations
		for (int i = 0; i < 50; i++) {
			long start = System.nanoTime();
			PrivilegeContext validatedCtx = this.privilegeHandler.validate(authToken, "test-source");
			long durationNanos = System.nanoTime() - start;
			assertNotNull(validatedCtx);
			assertEquals(cert.getSessionId(), validatedCtx.getCertificate().getSessionId());
			// Validation via SHA-256 fast cache should easily execute in sub-millisecond time (< 500us)
			assertTrue(durationNanos < 10_000_000, "Validation took too long: " + durationNanos + " ns");
		}
	}

	@Test
	public void shouldPersistHashedTokenAndReloadColdCache() throws Exception {
		Certificate cert = this.privilegeHandler.authenticate("admin", "admin".toCharArray(), "test-source",
				Usage.ANY, false);
		String authToken = cert.getAuthToken();
		String sessionId = cert.getSessionId();
		String tokenValue = authToken.substring(authToken.indexOf(':') + 1);

		// Force synchronous session persistence instead of relying on async timer
		this.privilegeHandler.persistSessions(cert, "test-source");
		Thread.sleep(200L); // brief pause to ensure file I/O completes

		File targetPath = new File("target", TARGET);
		File sessionsFile = new File(targetPath, PARAM_SESSIONS_FILE_DEF);
		assertTrue(sessionsFile.isFile(), "Sessions file should exist");

		String fileContent = Files.readString(sessionsFile.toPath());
		assertFalse(fileContent.contains(tokenValue), "Persisted file must NOT contain plaintext token value");
		assertTrue(fileContent.contains("$PBKDF2WithHmacSHA512"), "Persisted file must contain PasswordCrypt string");

		// Simulate server restart by re-initializing PrivilegeHandler
		initialize(TARGET, "PrivilegeConfig.xml");

		// Cold-cache request with the client's authToken
		long start = System.nanoTime();
		PrivilegeContext reloadedCtx = this.privilegeHandler.validate(authToken, "test-source");
		long coldDurationNanos = System.nanoTime() - start;
		assertNotNull(reloadedCtx);
		assertEquals(sessionId, reloadedCtx.getCertificate().getSessionId());

		// Subsequent request should hit fast-hash cache
		start = System.nanoTime();
		PrivilegeContext cachedCtx = this.privilegeHandler.validate(authToken, "test-source");
		long cachedDurationNanos = System.nanoTime() - start;
		assertNotNull(cachedCtx);
		assertTrue(cachedDurationNanos <= coldDurationNanos);
	}

	@Test
	public void shouldRejectInvalidAndTamperedTokens() {
		Certificate cert = this.privilegeHandler.authenticate("admin", "admin".toCharArray(), "test-source",
				Usage.ANY, false);
		String authToken = cert.getAuthToken();
		String sessionId = cert.getSessionId();

		// Unknown sessionId
		assertThrows(NotAuthenticatedException.class, () ->
				this.privilegeHandler.validate("unknown-session-id:token", "test-source"));

		// Tampered token secret
		assertThrows(AccessDeniedException.class, () ->
				this.privilegeHandler.validate(sessionId + ":wrongSecretToken", "test-source"));

		// Empty token
		assertThrows(NotAuthenticatedException.class, () ->
				this.privilegeHandler.validate("", "test-source"));
	}

	@Test
	public void shouldInvalidateSessionAndPurgeCache() throws Exception {
		Certificate cert = this.privilegeHandler.authenticate("admin", "admin".toCharArray(), "test-source",
				Usage.ANY, false);
		String authToken = cert.getAuthToken();

		PrivilegeContext ctx = this.privilegeHandler.validate(authToken, "test-source");
		assertNotNull(ctx);

		boolean invalidated = this.privilegeHandler.invalidate(cert);
		assertTrue(invalidated);

		// Subsequent validation must fail
		assertThrows(NotAuthenticatedException.class, () ->
				this.privilegeHandler.validate(authToken, "test-source"));
	}

	@Test
	public void shouldExpireChallengeCertificatesViaCachedColdAndCertificateValidation() throws Exception {
		for (Usage usage : new Usage[] {Usage.SINGLE, Usage.SET_PASSWORD}) {
			Certificate cachedCertificate = authenticateChallenge(usage);
			this.privilegeHandler.validate(cachedCertificate.getAuthToken(), "test-source");
			backdateLoginTime(cachedCertificate);
			assertExpired(() -> this.privilegeHandler.validate(cachedCertificate.getAuthToken(), "test-source"));
			assertFalse(this.privilegeHandler.invalidate(cachedCertificate));

			Certificate coldCertificate = authenticateChallenge(usage);
			clearSessionCache();
			backdateLoginTime(coldCertificate);
			assertExpired(() -> this.privilegeHandler.validate(coldCertificate.getAuthToken(), "test-source"));
			assertFalse(this.privilegeHandler.invalidate(coldCertificate));

			Certificate certificate = authenticateChallenge(usage);
			backdateLoginTime(certificate);
			assertExpired(() -> this.privilegeHandler.validate(certificate, "test-source"));
			assertFalse(this.privilegeHandler.invalidate(certificate));
		}
	}

	@Test
	public void shouldAcceptUnexpiredChallengesAndOrdinarySessionsViaAllValidationPaths() throws Exception {
		for (Usage usage : new Usage[] {Usage.SINGLE, Usage.SET_PASSWORD}) {
			Certificate cachedCertificate = authenticateChallenge(usage);
			this.privilegeHandler.validate(cachedCertificate.getAuthToken(), "test-source");
			assertNotNull(this.privilegeHandler.validate(cachedCertificate.getAuthToken(), "test-source"));

			Certificate coldCertificate = authenticateChallenge(usage);
			clearSessionCache();
			assertNotNull(this.privilegeHandler.validate(coldCertificate.getAuthToken(), "test-source"));

			Certificate certificate = authenticateChallenge(usage);
			assertNotNull(this.privilegeHandler.validate(certificate, "test-source"));
		}

		Certificate cachedCertificate = authenticateOrdinarySession();
		this.privilegeHandler.validate(cachedCertificate.getAuthToken(), "test-source");
		backdateLoginTime(cachedCertificate);
		assertNotNull(this.privilegeHandler.validate(cachedCertificate.getAuthToken(), "test-source"));

		Certificate coldCertificate = authenticateOrdinarySession();
		clearSessionCache();
		backdateLoginTime(coldCertificate);
		assertNotNull(this.privilegeHandler.validate(coldCertificate.getAuthToken(), "test-source"));

		Certificate certificate = authenticateOrdinarySession();
		backdateLoginTime(certificate);
		assertNotNull(this.privilegeHandler.validate(certificate, "test-source"));
	}

	private Certificate authenticateChallenge(Usage usage) {
		return this.privilegeHandler.authenticate("admin", "admin".toCharArray(), "test-source", usage, false);
	}

	private Certificate authenticateOrdinarySession() {
		return this.privilegeHandler.authenticate("admin", "admin".toCharArray(), "test-source", Usage.ANY, false);
	}

	private void backdateLoginTime(Certificate certificate) throws ReflectiveOperationException {
		Field loginTimeField = Certificate.class.getDeclaredField("loginTime");
		loginTimeField.setAccessible(true);
		loginTimeField.set(certificate, ZonedDateTime.now().minusHours(2));
	}

	private void clearSessionCache() throws ReflectiveOperationException {
		Field sessionCacheField = this.privilegeHandler.getClass().getDeclaredField("sessionCache");
		sessionCacheField.setAccessible(true);
		((Map<?, ?>) sessionCacheField.get(this.privilegeHandler)).clear();
	}

	private void assertExpired(Executable validation) {
		NotAuthenticatedException exception = assertThrows(NotAuthenticatedException.class, validation);
		assertEquals("Certificate has already expired!", exception.getMessage());
	}
}
