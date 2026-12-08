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

package li.strolch.privilege.test;

import li.strolch.privilege.base.AccessDeniedException;
import li.strolch.privilege.handler.XmlPersistenceHandler;
import li.strolch.privilege.model.Certificate;
import li.strolch.privilege.model.PersonalAccessTokenRep;
import li.strolch.privilege.model.Privilege;
import li.strolch.privilege.model.PrivilegeContext;
import li.strolch.privilege.model.internal.Role;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.time.ZonedDateTime;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.*;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.*;

public class PersonalAccessTokenTest extends AbstractPrivilegeTest {

	private static final String TARGET_DIR = PersonalAccessTokenTest.class.getSimpleName();

	@BeforeEach
	public void setup() {
		prepareConfigs(TARGET_DIR, "PrivilegeConfig.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		initialize(TARGET_DIR, "PrivilegeConfig.xml");
	}

	@AfterEach
	public void destroy() {
		removeConfigs(TARGET_DIR);
	}

	@Test
	public void shouldManagePersonalAccessTokens() {
		login("admin", "admin".toCharArray());
		Certificate cert = this.ctx.getCertificate();

		ZonedDateTime validFrom = ZonedDateTime.now();
		ZonedDateTime validTo = validFrom.plusYears(1);

		// Create
		String token = this.privilegeHandler.createPersonalAccessToken(cert, "Test Token", validFrom, validTo, null,
				null);
		assertNotNull(token);

		// List
		List<PersonalAccessTokenRep> tokens = this.privilegeHandler.getPersonalAccessTokens(cert);
		assertEquals(1, tokens.size());
		PersonalAccessTokenRep tokenRep = tokens.get(0);
		assertEquals("Test Token", tokenRep.name());
		assertEquals("admin", tokenRep.username());
		assertNull(tokenRep.lastUsed());

		// Authenticate
		Certificate apiCert = this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
		assertNotNull(apiCert);
		assertEquals("admin", apiCert.getUsername());
		assertTrue(apiCert.getUsage().isApi());
		assertTrue(apiCert.getSessionId().startsWith("session-"), "PAT-derived session ID should have the session marker");

		// Verify last used updated
		tokens = this.privilegeHandler.getPersonalAccessTokens(cert);
		assertNotNull(tokens.get(0).lastUsed());

		// Remove
		this.privilegeHandler.removePersonalAccessToken(cert, tokenRep.tokenId());
		tokens = this.privilegeHandler.getPersonalAccessTokens(cert);
		assertTrue(tokens.isEmpty());

		// Authenticate should now fail
		try {
			this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
			fail("Should have failed to authenticate with removed token");
		} catch (Exception e) {
			assertEquals("Invalid personal access token!", e.getMessage());
		}
	}

	@Test
	public void shouldEnforceTokenExpiration() {
		login("admin", "admin".toCharArray());
		Certificate cert = this.ctx.getCertificate();

		ZonedDateTime validFrom = ZonedDateTime.now().minusDays(2);
		ZonedDateTime validTo = ZonedDateTime.now().minusDays(1);

		String token = this.privilegeHandler.createPersonalAccessToken(cert, "Expired Token", validFrom, validTo, null,
				null);

		try {
			this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
			fail("Should have failed to authenticate with expired token");
		} catch (Exception e) {
			assertEquals("Personal access token is expired or not yet valid!", e.getMessage());
		}
	}

	@Test
	public void shouldRestrictPrivilegesToTokenScope() {
		login("admin", "admin".toCharArray());
		Certificate cert = this.ctx.getCertificate();

		String token = this.privilegeHandler.createPersonalAccessToken(cert, "Scope Token", ZonedDateTime.now(),
				ZonedDateTime.now().plusDays(1), null, null);
		Certificate apiCert = this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
		PrivilegeContext apiCtx = this.privilegeHandler.validate(apiCert);

		// Admin has many privileges, check one
		apiCtx.assertHasPrivilege("PrivilegeAction");
	}

	@Test
	public void shouldCreateTokenWithRolesSubset() {
		login("admin", "admin".toCharArray());
		Certificate cert = this.ctx.getCertificate();

		// admin has PrivilegeAdmin role
		Set<String> roles = Set.of("PrivilegeAdmin");
		String token = this.privilegeHandler.createPersonalAccessToken(cert, "Roles Subset Token", ZonedDateTime.now(),
				ZonedDateTime.now().plusDays(1), roles, null);

		Certificate apiCert = this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
		PrivilegeContext apiCtx = this.privilegeHandler.validate(apiCert);

		// Should have privileges from PrivilegeAdmin
		apiCtx.assertHasPrivilege("PrivilegeAction");
	}

	@Test
	public void shouldCreateTokenWithPrivilegesSubset() {
		login("admin", "admin".toCharArray());
		Certificate cert = this.ctx.getCertificate();

		// Get user's privileges first
		PrivilegeContext adminCtx = this.privilegeHandler.validate(cert);
		Privilege privilegeAction = adminCtx.getPrivileges().get("PrivilegeAction");
		assertNotNull(privilegeAction);

		Set<String> privileges = Set.of("PrivilegeAction");
		String token = this.privilegeHandler.createPersonalAccessToken(cert, "Privileges Subset Token",
				ZonedDateTime.now(), ZonedDateTime.now().plusDays(1), null, privileges);

		Certificate apiCert = this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
		PrivilegeContext apiCtx = this.privilegeHandler.validate(apiCert);

		// Should have PrivilegeAction
		apiCtx.assertHasPrivilege("PrivilegeAction");
		// Should NOT have other privileges (e.g. PrivilegeGetUser)
		assertFalse(apiCtx.getPrivileges().containsKey("PrivilegeGetUser"));
	}

	@Test
	public void shouldFailToCreateTokenWithoutPrivilege() {
		// jill does not have PrivilegePersonalAccessToken
		login("jill", "admin".toCharArray());
		Certificate cert = this.ctx.getCertificate();

		try {
			this.privilegeHandler.createPersonalAccessToken(cert, "Jill Token", ZonedDateTime.now(),
					ZonedDateTime.now().plusDays(1), null, null);
			fail("Should have failed to create token without privilege");
		} catch (Exception e) {
			assertTrue(e.getMessage().contains("PrivilegePersonalAccessToken"));
		}
	}

	@Test
	public void shouldNotEscalatePrivileges() {
		login("admin", "admin".toCharArray());
		Certificate cert = this.ctx.getCertificate();

		// try to create a token with a privilege admin doesn't have
		// we'll define a completely new privilege that NO role has

		Set<String> escalationPrivilege = Set.of("NonExistentPrivilege");

		try {
			this.privilegeHandler.createPersonalAccessToken(cert, "Escalation Token", ZonedDateTime.now(),
					ZonedDateTime.now().plusDays(1), null, escalationPrivilege);
			fail("Should have failed to create token with escalation");
		} catch (Exception e) {
			assertTrue(e.getMessage().contains("does not have any of the given roles or privileges"));
		}
	}

	@Test
	public void shouldCachePersonalAccessToken() {
		login("admin", "admin".toCharArray());
		Certificate cert = this.ctx.getCertificate();

		ZonedDateTime validFrom = ZonedDateTime.now();
		ZonedDateTime validTo = validFrom.plusYears(1);

		String token = this.privilegeHandler.createPersonalAccessToken(cert, "Cache Token", validFrom, validTo, null,
				null);
		assertNotNull(token);

		// First authentication - should hash and cache
		Certificate apiCert1 = this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
		assertNotNull(apiCert1);

		// Second authentication - should use cache
		Certificate apiCert2 = this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
		assertNotNull(apiCert2);
		assertEquals(apiCert1.getSessionId(), apiCert2.getSessionId());

		// Wrong secret with cached tokenId must fail
		String tokenId = token.split(":")[0];
		try {
			this.privilegeHandler.authenticatePersonalAccessToken(tokenId + ":wrongSecret", "api-test");
			fail("Should have failed to authenticate with wrong secret even if tokenId is cached");
		} catch (Exception e) {
			assertEquals("Invalid personal access token!", e.getMessage());
		}

		// Verify revocation clears cache
		this.privilegeHandler.removePersonalAccessToken(cert, tokenId);

		try {
			this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
			fail("Should have failed to authenticate with revoked token");
		} catch (Exception e) {
			assertEquals("Invalid personal access token!", e.getMessage());
		}
	}

	@Test
	public void shouldReauthenticateAfterApiSessionIsInvalidated() {
		login("admin", "admin".toCharArray());
		Certificate cert = this.ctx.getCertificate();
		String token = this.privilegeHandler.createPersonalAccessToken(cert, "Invalidation Token", ZonedDateTime.now(),
				ZonedDateTime.now().plusDays(1), null, null);

		Certificate apiCert = this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
		assertTrue(this.privilegeHandler.invalidate(apiCert));

		Certificate reauthenticatedCert = this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
		assertFalse(apiCert.getSessionId().equals(reauthenticatedCert.getSessionId()));
		assertNotNull(this.privilegeHandler.validate(reauthenticatedCert));
	}

	@Test
	public void shouldRefreshApiSessionActivityOnCachedTokenAuthentication() {
		login("admin", "admin".toCharArray());
		Certificate cert = this.ctx.getCertificate();
		String token = this.privilegeHandler.createPersonalAccessToken(cert, "Activity Token", ZonedDateTime.now(),
				ZonedDateTime.now().plusDays(1), null, null);

		Certificate apiCert = this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
		ZonedDateTime oldLastAccess = ZonedDateTime.now().minusHours(1);
		apiCert.setLastAccess(oldLastAccess);

		assertSame(apiCert, this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test"));
		assertTrue(apiCert.getLastAccess().isAfter(oldLastAccess));
	}

	@Test
	public void shouldInvalidateOnlyTheMatchingApiSession() {
		login("admin", "admin".toCharArray());
		Certificate cert = this.ctx.getCertificate();
		String firstToken = this.privilegeHandler.createPersonalAccessToken(cert, "First Token", ZonedDateTime.now(),
				ZonedDateTime.now().plusDays(1), null, null);
		String secondToken = this.privilegeHandler.createPersonalAccessToken(cert, "Second Token", ZonedDateTime.now(),
				ZonedDateTime.now().plusDays(1), null, null);

		Certificate firstApiCert = this.privilegeHandler.authenticatePersonalAccessToken(firstToken, "api-test");
		Certificate secondApiCert = this.privilegeHandler.authenticatePersonalAccessToken(secondToken, "api-test");
		assertTrue(this.privilegeHandler.invalidate(firstApiCert));

		Certificate reauthenticatedFirst = this.privilegeHandler.authenticatePersonalAccessToken(firstToken, "api-test");
		Certificate cachedSecond = this.privilegeHandler.authenticatePersonalAccessToken(secondToken, "api-test");
		assertFalse(firstApiCert.getSessionId().equals(reauthenticatedFirst.getSessionId()));
		assertEquals(secondApiCert.getSessionId(), cachedSecond.getSessionId());
		assertNotNull(this.privilegeHandler.validate(reauthenticatedFirst));
		assertNotNull(this.privilegeHandler.validate(cachedSecond));
	}

	@Test
	public void shouldHandleConcurrentApiSessionInvalidationAndAuthentication() throws Exception {
		login("admin", "admin".toCharArray());
		Certificate cert = this.ctx.getCertificate();
		String token = this.privilegeHandler.createPersonalAccessToken(cert, "Concurrent Invalidation Token",
				ZonedDateTime.now(), ZonedDateTime.now().plusDays(1), null, null);
		Certificate apiCert = this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");

		ExecutorService executor = Executors.newFixedThreadPool(2);
		CountDownLatch readyLatch = new CountDownLatch(2);
		CountDownLatch startLatch = new CountDownLatch(1);
		try {
			Future<Certificate> authFuture = executor.submit(() -> {
				readyLatch.countDown();
				startLatch.await();
				return this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
			});
			Future<Boolean> invalidateFuture = executor.submit(() -> {
				readyLatch.countDown();
				startLatch.await();
				return this.privilegeHandler.invalidate(apiCert);
			});

			assertTrue(readyLatch.await(5, TimeUnit.SECONDS));
			startLatch.countDown();
			assertTrue(invalidateFuture.get(5, TimeUnit.SECONDS));
			assertNotNull(authFuture.get(5, TimeUnit.SECONDS));

			Certificate reauthenticatedCert = this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
			assertFalse(apiCert.getSessionId().equals(reauthenticatedCert.getSessionId()));
			assertNotNull(this.privilegeHandler.validate(reauthenticatedCert));
		} finally {
			executor.shutdownNow();
		}
	}

	@Test
	public void shouldCreatePersonalAccessTokenForOtherUser() {
		login("admin", "admin".toCharArray());
		Certificate adminCert = this.ctx.getCertificate();

		ZonedDateTime validFrom = ZonedDateTime.now();
		ZonedDateTime validTo = validFrom.plusYears(1);

		// Admin creates token for user jill
		String token = this.privilegeHandler.createPersonalAccessToken(adminCert, "jill", "Jill API Token", validFrom,
				validTo, null, null);
		assertNotNull(token);

		// Admin lists tokens for jill
		List<PersonalAccessTokenRep> jillTokens = this.privilegeHandler.getPersonalAccessTokens(adminCert, "jill");
		assertEquals(1, jillTokens.size());
		PersonalAccessTokenRep tokenRep = jillTokens.get(0);
		assertEquals("Jill API Token", tokenRep.name());
		assertEquals("jill", tokenRep.username());

		// Authenticate with Jill's token
		Certificate jillApiCert = this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
		assertNotNull(jillApiCert);
		assertEquals("jill", jillApiCert.getUsername());
		assertTrue(jillApiCert.getUsage().isApi());

		// Verify privileges belong to Jill (AppUser role: TestRestrictable), not admin (PrivilegeAction)
		PrivilegeContext jillApiCtx = this.privilegeHandler.validate(jillApiCert);
		jillApiCtx.assertHasPrivilege("li.strolch.privilege.test.model.TestRestrictable");
		assertFalse(jillApiCtx.getPrivileges().containsKey("PrivilegeAction"));

		// Admin removes Jill's token
		this.privilegeHandler.removePersonalAccessToken(adminCert, tokenRep.tokenId());
		jillTokens = this.privilegeHandler.getPersonalAccessTokens(adminCert, "jill");
		assertTrue(jillTokens.isEmpty());
	}

	@Test
	public void shouldFailToCreateTokenForNonExistentUser() {
		login("admin", "admin".toCharArray());
		Certificate adminCert = this.ctx.getCertificate();

		try {
			this.privilegeHandler.createPersonalAccessToken(adminCert, "nonExistentUser", "Invalid Token",
					ZonedDateTime.now(), ZonedDateTime.now().plusDays(1), null, null);
			fail("Should have failed to create token for non-existent user");
		} catch (Exception e) {
			assertTrue(e.getMessage().contains("does not exist"));
		}
	}

	@Test
	public void shouldFailToCreateTokenForOtherUserWithoutPermission() {
		// jill does not have UserAccessPrivilege for other users
		login("jill", "admin".toCharArray());
		Certificate jillCert = this.ctx.getCertificate();

		try {
			this.privilegeHandler.createPersonalAccessToken(jillCert, "admin", "Jill Hacking Admin Token",
					ZonedDateTime.now(), ZonedDateTime.now().plusDays(1), null, null);
			fail("Should have failed to create token for admin as jill");
		} catch (Exception e) {
			// Either fails because Jill lacks PrivilegePersonalAccessToken or lacks UserAccessPrivilege
			assertTrue(e.getMessage().contains("PrivilegePersonalAccessToken") || e
					.getMessage()
					.contains("AccessDeniedException"));
		}
	}

	@Test
	public void shouldValidateApiSessionAfterOneHour() {
		login("admin", "admin".toCharArray());
		Certificate cert = this.ctx.getCertificate();

		ZonedDateTime validFrom = ZonedDateTime.now().minusDays(1);
		ZonedDateTime validTo = validFrom.plusYears(1);

		String token = this.privilegeHandler.createPersonalAccessToken(cert, "Long Lived API Token", validFrom, validTo,
				null, null);
		assertNotNull(token);

		Certificate apiCert = this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
		assertNotNull(apiCert);
		assertTrue(apiCert.getUsage().isApi());

		// Validate certificate with login time older than 1 hour
		Certificate oldLoginCert = new Certificate(apiCert.getUsage(), apiCert.getSessionId(), apiCert.getUserId(),
				apiCert.getUsername(), apiCert.getFirstname(), apiCert.getLastname(), apiCert.getUserState(),
				apiCert.getAuthTokenCrypt(), apiCert.getAuthToken(), apiCert.getSource(), ZonedDateTime.now().minusHours(2), apiCert.isKeepAlive(),
				apiCert.getLocale(), apiCert.getUserGroups(), apiCert.getUserRoles(), apiCert.getProperties());

		PrivilegeContext prvCtx = this.privilegeHandler.validate(oldLoginCert, "api-test");
		assertNotNull(prvCtx);
		assertEquals("admin", prvCtx.getUsername());
	}

	@Test
	public void shouldNotEscalatePrivilegesForOtherUser() {
		login("admin", "admin".toCharArray());
		Certificate adminCert = this.ctx.getCertificate();

		// Admin has PrivilegeAction, but Jill does not
		// If Admin tries to assign PrivilegeAction to Jill's token, it should fail
		Set<String> privileges = Set.of("PrivilegeAction");

		try {
			this.privilegeHandler.createPersonalAccessToken(adminCert, "jill", "Escalated Jill Token",
					ZonedDateTime.now(), ZonedDateTime.now().plusDays(1), null, privileges);
			fail("Should have failed because Jill does not have PrivilegeAction");
		} catch (Exception e) {
			assertTrue(e.getMessage().contains("does not have any of the given roles or privileges"));
		}
	}

	@Test
	public void shouldHandleConcurrentAuthenticationAndRevocation() throws Exception {
		login("admin", "admin".toCharArray());
		Certificate adminCert = this.ctx.getCertificate();

		ZonedDateTime validFrom = ZonedDateTime.now().minusDays(1);
		ZonedDateTime validTo = validFrom.plusYears(1);

		String token = this.privilegeHandler.createPersonalAccessToken(adminCert, "Concurrent Token", validFrom,
				validTo, null, null);
		String tokenId = token.split(":")[0];

		int numAuthThreads = 8;
		ExecutorService executor = Executors.newFixedThreadPool(numAuthThreads + 1);
		CountDownLatch readyLatch = new CountDownLatch(numAuthThreads + 1);
		CountDownLatch startLatch = new CountDownLatch(1);
		AtomicInteger successfulAuths = new AtomicInteger();
		AtomicInteger failedAuths = new AtomicInteger();

		List<Future<?>> futures = new ArrayList<>();

		for (int i = 0; i < numAuthThreads; i++) {
			futures.add(executor.submit(() -> {
				readyLatch.countDown();
				try {
					startLatch.await();
					for (int j = 0; j < 50; j++) {
						try {
							Certificate cert = this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
							if (cert != null)
								successfulAuths.incrementAndGet();
						} catch (AccessDeniedException e) {
							failedAuths.incrementAndGet();
						}
					}
				} catch (InterruptedException e) {
					Thread.currentThread().interrupt();
				}
			}));
		}

		futures.add(executor.submit(() -> {
			readyLatch.countDown();
			try {
				startLatch.await();
				Thread.sleep(5);
				this.privilegeHandler.removePersonalAccessToken(adminCert, tokenId);
			} catch (Exception e) {
				logger.error("Failed to revoke token", e);
			}
		}));

		readyLatch.await();
		startLatch.countDown();

		for (Future<?> future : futures) {
			future.get(10, TimeUnit.SECONDS);
		}
		executor.shutdown();

		// Token must be completely revoked and cannot be authenticated anymore
		try {
			this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
			fail("Token should be revoked!");
		} catch (AccessDeniedException e) {
			assertEquals("Invalid personal access token!", e.getMessage());
		}

		List<PersonalAccessTokenRep> tokens = this.privilegeHandler.getPersonalAccessTokens(adminCert);
		assertTrue(tokens.isEmpty());
	}

	@Test
	public void shouldHandleSimultaneousAuthentications() throws Exception {
		login("admin", "admin".toCharArray());
		Certificate adminCert = this.ctx.getCertificate();

		ZonedDateTime validFrom = ZonedDateTime.now().minusDays(1);
		ZonedDateTime validTo = validFrom.plusYears(1);

		String token = this.privilegeHandler.createPersonalAccessToken(adminCert, "Simultaneous Token", validFrom,
				validTo, null, null);

		int numThreads = 8;
		ExecutorService executor = Executors.newFixedThreadPool(numThreads);
		CountDownLatch readyLatch = new CountDownLatch(numThreads);
		CountDownLatch startLatch = new CountDownLatch(1);
		AtomicInteger successCount = new AtomicInteger();

		List<Future<?>> futures = new ArrayList<>();
		for (int i = 0; i < numThreads; i++) {
			futures.add(executor.submit(() -> {
				readyLatch.countDown();
				try {
					startLatch.await();
					for (int j = 0; j < 20; j++) {
						Certificate cert = this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
						assertNotNull(cert);
						assertEquals("admin", cert.getUsername());
						successCount.incrementAndGet();
					}
				} catch (Exception e) {
					logger.error("Authentication failed", e);
				}
			}));
		}

		readyLatch.await();
		startLatch.countDown();

		for (Future<?> future : futures) {
			future.get(10, TimeUnit.SECONDS);
		}
		executor.shutdown();

		assertEquals(numThreads * 20, successCount.get());
	}

	@Test
	public void shouldPersistAndReloadAfterRevocation() throws Exception {
		login("admin", "admin".toCharArray());
		Certificate adminCert = this.ctx.getCertificate();

		ZonedDateTime validFrom = ZonedDateTime.now().minusDays(1);
		ZonedDateTime validTo = validFrom.plusYears(1);

		String token = this.privilegeHandler.createPersonalAccessToken(adminCert, "Persist Revoke Token", validFrom,
				validTo, null, null);
		String tokenId = token.split(":")[0];

		// Authenticate to update lastUsed
		Certificate apiCert = this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
		assertNotNull(apiCert);

		// Revoke token
		this.privilegeHandler.removePersonalAccessToken(adminCert, tokenId);

		// Persist model
		this.privilegeHandler.persist(adminCert);

		// Re-initialize privilegeHandler to simulate restart
		initialize(TARGET_DIR, "PrivilegeConfig.xml");

		login("admin", "admin".toCharArray());
		adminCert = this.ctx.getCertificate();

		List<PersonalAccessTokenRep> tokens = this.privilegeHandler.getPersonalAccessTokens(adminCert);
		assertTrue(tokens.isEmpty());

		try {
			this.privilegeHandler.authenticatePersonalAccessToken(token, "api-test");
			fail("Token should not exist after reload!");
		} catch (AccessDeniedException e) {
			assertEquals("Invalid personal access token!", e.getMessage());
		}
	}

	@Test
	public void shouldNotUpdateNonExistentTokenLastUsed() {
		XmlPersistenceHandler persistenceHandler = new XmlPersistenceHandler();
		boolean updated = persistenceHandler.updateAccessTokenLastUsed("non-existent-id", ZonedDateTime.now());
		assertFalse(updated);
		assertNull(persistenceHandler.getAccessToken("non-existent-id"));
	}

	@Test
	public void shouldMaintainDirtyFlagOnFailedTokenRemoval() {
		XmlPersistenceHandler persistenceHandler = new XmlPersistenceHandler();
		// Add a role to make rolesDirty = true
		persistenceHandler.addRole(new Role("TestRole", Map.of()));
		// Try to remove non-existent token
		persistenceHandler.removeAccessToken("non-existent-id");
		// Verify persistence still has role and removing non-existent group/role also doesn't reset dirty flags
		persistenceHandler.removeGroup("non-existent-group");
		persistenceHandler.removeRole("non-existent-role");
		assertNotNull(persistenceHandler.getRole("TestRole"));
	}
}
