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
import li.strolch.privilege.base.ExternalIdentityPendingException;
import li.strolch.privilege.base.NotAuthenticatedException;
import li.strolch.privilege.base.PrivilegeException;
import li.strolch.privilege.handler.DefaultPrivilegeHandler;
import li.strolch.privilege.handler.PrivilegeHandler;
import li.strolch.privilege.handler.XmlPersistenceHandler;
import li.strolch.privilege.helper.PrivilegeInitializer;
import li.strolch.privilege.model.Certificate;
import li.strolch.privilege.model.Group;
import li.strolch.privilege.model.Privilege;
import li.strolch.privilege.model.UserState;
import li.strolch.privilege.model.internal.ExternalIdentity;
import li.strolch.privilege.model.internal.ExternalIdentityBinding;
import li.strolch.privilege.model.internal.Role;
import li.strolch.privilege.model.internal.User;
import li.strolch.privilege.model.internal.UserHistory;
import li.strolch.privilege.xml.CertificateStubsSaxReader.CertificateStub;
import li.strolch.utils.helper.FileHelper;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.io.File;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.temporal.ChronoUnit;
import java.util.*;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;

import static li.strolch.privilege.helper.XmlConstants.*;
import static org.junit.jupiter.api.Assertions.*;

public class XmlPersistenceHandlerTest extends AbstractPrivilegeTest {

	private static final String TARGET_DST = XmlPersistenceHandlerTest.class.getSimpleName();
	private static final String BASE_PATH = "target/" + TARGET_DST;

	private Path externalBasePath;
	private List<XmlPersistenceHandler> openedHandlers;

	@BeforeAll
	public static void init() {
		removeConfigs(TARGET_DST);
		prepareConfigs(TARGET_DST, "PrivilegeConfig.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
	}

	@AfterAll
	public static void destroy() {
		removeConfigs(TARGET_DST);
	}

	@BeforeEach
	public void setup() throws Exception {
		FileHelper.setAtomicMoveSupported(true);
		this.openedHandlers = new ArrayList<>();
		initialize(TARGET_DST, "PrivilegeConfig.xml");
		this.externalBasePath = Files.createTempDirectory(Path.of(BASE_PATH), "external-identity-");
		copyModelFixtures(this.externalBasePath);
	}

	@AfterEach
	public void resetAtomicMove() {
		for (XmlPersistenceHandler handler : this.openedHandlers)
			handler.close();
		this.openedHandlers.clear();
		if (this.privilegeHandler != null) {
			try {
				this.privilegeHandler.stop();
			} finally {
				this.privilegeHandler.getPersistenceHandler().close();
				this.privilegeHandler = null;
			}
		}
		FileHelper.setAtomicMoveSupported(true);
	}

	@Test
	public void shouldPersistWhenAtomicMoveNotSupported() throws Exception {
		FileHelper.setAtomicMoveSupported(false);
		assertFalse(FileHelper.isAtomicMoveSupported());

		XmlPersistenceHandler handler = newHandler();
		Map<String, String> params = ordinaryPersistenceParameters();
		handler.initialize(params);

		User newUser = new User("888", "fallbackuser", null, "Fallback", "User", UserState.ENABLED, Set.of("GroupA"),
				Set.of("AppUser"), Locale.getDefault(), Collections.emptyMap(), false, UserHistory.EMPTY);
		handler.addUser(newUser);

		boolean saved = handler.persist();
		assertTrue(saved, "Handler should have saved changes without atomic move");

		File usersFile = this.externalBasePath.resolve("PrivilegeUsers.xml").toFile();
		String updatedContent = Files.readString(usersFile.toPath());
		assertTrue(updatedContent.contains("fallbackuser"), "Updated file should contain fallback user");
	}

	@Test
	public void shouldPersistChangesAtomically() throws Exception {
		XmlPersistenceHandler handler = newHandler();
		Map<String, String> params = ordinaryPersistenceParameters();
		handler.initialize(params);

		File usersFile = this.externalBasePath.resolve("PrivilegeUsers.xml").toFile();
		File usersTmpFile = this.externalBasePath.resolve("PrivilegeUsers.xml.tmp").toFile();
		String originalContent = Files.readString(usersFile.toPath());
		assertFalse(originalContent.isEmpty(), "Users file should not be empty");
		assertFalse(usersTmpFile.exists(), "Tmp file should not exist initially");

		// Add a new user and persist
		User newUser = new User("999", "newuser", null, "New", "User", UserState.ENABLED, Set.of("GroupA"),
				Set.of("AppUser"), Locale.getDefault(), Collections.emptyMap(), false, UserHistory.EMPTY);
		handler.addUser(newUser);

		boolean saved = handler.persist();
		assertTrue(saved, "Handler should have saved changes");
		assertFalse(usersTmpFile.exists(), "Tmp file should be removed after atomic move");

		String updatedContent = Files.readString(usersFile.toPath());
		assertTrue(updatedContent.contains("newuser"), "Updated file should contain new user");

		// Reload to verify integrity
		handler.close();
		XmlPersistenceHandler reloadedHandler = newHandler();
		reloadedHandler.initialize(params);
		assertNotNull(reloadedHandler.getUser("newuser"), "Reloaded handler should contain new user");
	}

	@Test
	public void shouldPersistGroupsAtomically() throws Exception {
		XmlPersistenceHandler handler = newHandler();
		Map<String, String> params = ordinaryPersistenceParameters();
		handler.initialize(params);

		File groupsFile = this.externalBasePath.resolve("PrivilegeGroups.xml").toFile();
		File groupsTmpFile = this.externalBasePath.resolve("PrivilegeGroups.xml.tmp").toFile();
		assertFalse(groupsTmpFile.exists(), "Tmp file should not exist initially");

		Group newGroup = new Group("GroupNew", Set.of("AppUser"), Collections.emptyMap());
		handler.addGroup(newGroup);

		boolean saved = handler.persist();
		assertTrue(saved, "Handler should have saved changes");
		assertFalse(groupsTmpFile.exists(), "Tmp file should be removed after atomic move");

		String updatedContent = Files.readString(groupsFile.toPath());
		assertTrue(updatedContent.contains("GroupNew"), "Updated file should contain new group");

		handler.close();
		XmlPersistenceHandler reloadedHandler = newHandler();
		reloadedHandler.initialize(params);
		assertNotNull(reloadedHandler.getGroup("GroupNew"), "Reloaded handler should contain new group");
	}

	@Test
	public void shouldPersistRolesAtomically() throws Exception {
		XmlPersistenceHandler handler = newHandler();
		Map<String, String> params = ordinaryPersistenceParameters();
		handler.initialize(params);

		File rolesFile = this.externalBasePath.resolve("PrivilegeRoles.xml").toFile();
		File rolesTmpFile = this.externalBasePath.resolve("PrivilegeRoles.xml.tmp").toFile();
		assertFalse(rolesTmpFile.exists(), "Tmp file should not exist initially");

		Privilege priv = new Privilege("TestPriv", "DefaultPrivilege", true, Collections.emptySet(),
				Collections.emptySet());
		Role newRole = new Role("RoleNew", Map.of("TestPriv", priv));
		handler.addRole(newRole);

		boolean saved = handler.persist();
		assertTrue(saved, "Handler should have saved changes");
		assertFalse(rolesTmpFile.exists(), "Tmp file should be removed after atomic move");

		String updatedContent = Files.readString(rolesFile.toPath());
		assertTrue(updatedContent.contains("RoleNew"), "Updated file should contain new role");

		handler.close();
		XmlPersistenceHandler reloadedHandler = newHandler();
		reloadedHandler.initialize(params);
		assertNotNull(reloadedHandler.getRole("RoleNew"), "Reloaded handler should contain new role");
	}

	@Test
	public void shouldNotTruncateFileOnFailure() throws Exception {
		XmlPersistenceHandler handler = newHandler();
		Map<String, String> params = ordinaryPersistenceParameters();
		handler.initialize(params);

		File usersFile = this.externalBasePath.resolve("PrivilegeUsers.xml").toFile();
		String contentBefore = Files.readString(usersFile.toPath());
		long sizeBefore = usersFile.length();
		assertTrue(sizeBefore > 0, "Initial file size must be > 0");

		// Verify existing file is untouched when no changes are dirty
		assertFalse(handler.persist());
		assertEquals(sizeBefore, usersFile.length(), "File size should remain unchanged");
		assertEquals(contentBefore, Files.readString(usersFile.toPath()), "File content should remain identical");
	}

	@Test
	public void shouldAtomicallyCreateResolveAndPersistExternalIdentityControls() {
		XmlPersistenceHandler handler = newExternalIdentityHandler();
		ExternalIdentity identity = new ExternalIdentity("https://issuer.example", "subject-" + UUID.randomUUID(), false,
				null);
		User pending = newExternalCandidate("oidc-user-" + UUID.randomUUID(), identity);

		try {
			User created = handler.createOrResolveExternalIdentity(pending);
			assertNotNull(created.getUserId());
			assertEquals(UserState.REMOTE, created.getUserState());
			assertTrue(created.getRoles().isEmpty());
			assertEquals(created.getUserId(), handler.createOrResolveExternalIdentity(
					newExternalCandidate("renamed-provider-name", identity)).getUserId());
			assertEquals(pending.getUsername(), handler.getUserById(created.getUserId()).getUsername());

			User updated = handler.updateExternalIdentity(created.getUserId(), identity.withRoleOverride(Set.of()));
			assertNotNull(updated.getExternalIdentity().roleOverride());
			assertTrue(updated.getExternalIdentity().roleOverride().isEmpty());
			updated = handler.updateExternalIdentity(created.getUserId(), updated.getExternalIdentity().withBlocked(true));
			assertTrue(updated.getExternalIdentity().blocked());
			assertEquals(2, updated.getAuthorizationVersion());
		} finally {
			handler.close();
		}

		XmlPersistenceHandler reloaded = newExternalIdentityHandler();
		try {
			User restored = reloaded.getUserById(findUserIdForIdentity(reloaded, identity));
			assertNotNull(restored);
			assertEquals(identity.issuer(), restored.getExternalIdentity().issuer());
			assertEquals(identity.subject(), restored.getExternalIdentity().subject());
			assertTrue(restored.getExternalIdentity().blocked());
			assertNotNull(restored.getExternalIdentity().roleOverride());
			assertTrue(restored.getExternalIdentity().roleOverride().isEmpty());
			assertEquals(2, restored.getAuthorizationVersion());
			assertThrows(IllegalStateException.class, () -> reloaded.createOrResolveExternalIdentity(pending),
					"A blocked identity must not be resolved for sign-in");
		} finally {
			reloaded.close();
		}
	}

	@Test
	public void shouldPersistMappedRolesAndRestoreThemWhenManualOverrideIsCleared() {
		XmlPersistenceHandler handler = newExternalIdentityHandler();
		ExternalIdentity identity = new ExternalIdentity("https://issuer.example", "mapped-" + UUID.randomUUID(), false,
				null);
		String userId;
		try {
			User created = handler.createOrResolveExternalIdentity(
					newExternalCandidate("mapped-user-" + UUID.randomUUID(), identity));
			userId = created.getUserId();
			User mapped = handler.applyExternalIdentityRoles(userId, Set.of("AppUser"));
			assertEquals(Set.of("AppUser"), mapped.getRoles());
			User overridden = handler.updateExternalIdentity(userId,
					mapped.getExternalIdentity().withRoleOverride(Set.of("MyRole")));
			assertEquals(Set.of("MyRole"), overridden.getRoles());
			User restored = handler.updateExternalIdentity(userId, overridden.getExternalIdentity().clearRoleOverride());
			assertEquals(Set.of("AppUser"), restored.getRoles());
		} finally {
			handler.close();
		}

		XmlPersistenceHandler reloaded = newExternalIdentityHandler();
		try {
			User restored = reloaded.getUserById(userId);
			assertNotNull(restored);
			assertEquals(Set.of("AppUser"), restored.getExternalIdentity().mappedRoles());
			assertEquals(Set.of("AppUser"), restored.getRoles());
			assertNull(restored.getExternalIdentity().roleOverride());
		} finally {
			reloaded.close();
		}
	}

	@Test
	public void shouldRejectLocalUsernameCollisionAndPreserveLocalAccount() {
		XmlPersistenceHandler handler = newExternalIdentityHandler();
		ExternalIdentity identity = new ExternalIdentity("https://issuer.example", "collision-" + UUID.randomUUID(), false,
				null);
		try {
			User localAdmin = handler.getUser("admin");
			assertNotNull(localAdmin);
			assertThrows(IllegalStateException.class,
					() -> handler.createOrResolveExternalIdentity(newExternalCandidate(localAdmin.getUsername(), identity)),
					"An external identity must not replace a local account");
			assertEquals(localAdmin.getUserId(), handler.getUser("admin").getUserId());
			assertNull(handler.getUser("admin").getExternalIdentity());
		} finally {
			handler.close();
		}
	}

	@Test
	public void shouldFailClosedAfterExternalIdentityUsersFileWriteFails() throws Exception {
		XmlPersistenceHandler handler = newExternalIdentityHandler();
		Path temporary = this.externalBasePath.resolve("PrivilegeUsers.xml.tmp");
		ExternalIdentity identity = new ExternalIdentity("https://issuer.example", "write-failure-" + UUID.randomUUID(),
				false, null);
		User candidate = newExternalCandidate("write-failure-user-" + UUID.randomUUID(), identity);
		try {
			Files.createDirectory(temporary);
			Files.writeString(temporary.resolve("blocker"), "not a file");
			XmlPersistenceHandler createHandler = handler;
			assertThrows(PrivilegeException.class, () -> createHandler.createOrResolveExternalIdentity(candidate));
			assertThrows(IllegalStateException.class, () -> createHandler.getUser(candidate.getUsername()),
					"Lookups must fail after the store reports an uncertain write");
			assertThrows(IllegalStateException.class, createHandler::getAllUsers,
					"Identity administration must fail after the store reports an uncertain write");
			handler.close();

			Files.delete(temporary.resolve("blocker"));
			Files.delete(temporary);
			handler = newExternalIdentityHandler();
			assertNull(handler.getUser(candidate.getUsername()), "Failed create must not be present after restart");
			User created = handler.createOrResolveExternalIdentity(candidate);
			assertEquals(0, created.getAuthorizationVersion());

			Files.createDirectory(temporary);
			Files.writeString(temporary.resolve("blocker"), "not a file");
			ExternalIdentity changed = identity.withRoleOverride(Set.of("AppUser"));
			XmlPersistenceHandler updateHandler = handler;
			assertThrows(PrivilegeException.class,
					() -> updateHandler.updateExternalIdentity(created.getUserId(), changed));
			assertThrows(IllegalStateException.class, () -> updateHandler.getUserById(created.getUserId()),
					"User state must not be trusted after a failed authorization write");
			handler.close();
			Files.delete(temporary.resolve("blocker"));
			Files.delete(temporary);
			handler = newExternalIdentityHandler();
			User unchanged = handler.getUserById(created.getUserId());
			assertEquals(identity, unchanged.getExternalIdentity());
			assertEquals(0, unchanged.getAuthorizationVersion());
		} finally {
			Files.deleteIfExists(temporary.resolve("blocker"));
			Files.deleteIfExists(temporary);
			handler.close();
		}
	}

	@Test
	public void shouldSerializeConcurrentCaseVariantUsernameClaims() throws Exception {
		XmlPersistenceHandler handler = newExternalIdentityHandler();
		String username = "case-race-" + UUID.randomUUID();
		CountDownLatch ready = new CountDownLatch(2);
		CountDownLatch start = new CountDownLatch(1);
		ExecutorService executor = Executors.newFixedThreadPool(2);
		try {
			Future<Boolean> first = executor.submit(() -> tryCreate(handler, ready, start, username,
					new ExternalIdentity("https://issuer.example", "first-" + UUID.randomUUID(), false, null)));
			Future<Boolean> second = executor.submit(() -> tryCreate(handler, ready, start, username.toUpperCase(Locale.ROOT),
					new ExternalIdentity("https://issuer.example", "second-" + UUID.randomUUID(), false, null)));
			assertTrue(ready.await(10, TimeUnit.SECONDS), "Both claimants must be ready");
			start.countDown();
			assertNotEquals(first.get(10, TimeUnit.SECONDS), second.get(10, TimeUnit.SECONDS),
					"Exactly one case-variant username claim must win");
			assertNotNull(handler.getUser(username));
		} finally {
			start.countDown();
			executor.shutdownNow();
			try {
				assertTrue(executor.awaitTermination(10, TimeUnit.SECONDS), "Claimants must terminate");
			} finally {
				handler.close();
			}
		}
	}

	@Test
	public void shouldSerializeLocalUserCreationAgainstExternalIdentityClaim() throws Exception {
		XmlPersistenceHandler handler = newExternalIdentityHandler();
		String username = "local-claim-race-" + UUID.randomUUID();
		CountDownLatch ready = new CountDownLatch(2);
		CountDownLatch start = new CountDownLatch(1);
		ExecutorService executor = Executors.newFixedThreadPool(2);
		try {
			Future<Boolean> local = executor.submit(() -> tryAddLocalUser(handler, ready, start, username));
			Future<Boolean> external = executor.submit(() -> tryCreate(handler, ready, start, username,
					new ExternalIdentity("https://issuer.example", "racing-subject-" + UUID.randomUUID(), false, null)));
			assertTrue(ready.await(10, TimeUnit.SECONDS), "Both account creators must be ready");
			start.countDown();
			assertNotEquals(local.get(10, TimeUnit.SECONDS), external.get(10, TimeUnit.SECONDS),
					"Exactly one local or external account claim must win");
			User stored = handler.getUser(username);
			assertNotNull(stored);
			if (stored.getExternalIdentity() == null) {
				assertEquals("local-id", stored.getUserId());
				assertEquals(UserState.ENABLED, stored.getUserState());
			} else {
				assertEquals(UserState.REMOTE, stored.getUserState());
				assertTrue(stored.getRoles().isEmpty());
			}
		} finally {
			start.countDown();
			executor.shutdownNow();
			try {
				assertTrue(executor.awaitTermination(10, TimeUnit.SECONDS), "Account creators must terminate");
			} finally {
				handler.close();
			}
		}
	}

	@Test
	public void shouldRejectExternalHandlerWhenOrdinaryHandlerAlreadyOwnsStore() {
		XmlPersistenceHandler ordinary = newHandler();
		ordinary.initialize(ordinaryPersistenceParameters());
		XmlPersistenceHandler external = newHandler();
		try {
			assertThrows(PrivilegeException.class, () -> external.initialize(externalIdentityParameters()),
					"An external-identity handler must not start beside an ordinary XML writer");
		} finally {
			external.close();
			ordinary.close();
		}
	}

	@Test
	public void shouldRequireExclusiveStoreLockForExternalIdentities() {
		XmlPersistenceHandler first = newExternalIdentityHandler();
		try {
			XmlPersistenceHandler second = newHandler();
			try {
				assertThrows(PrivilegeException.class, () -> second.initialize(ordinaryPersistenceParameters()),
						"An ordinary handler must not open an external-identity XML store");
			} finally {
				second.close();
			}
		} finally {
			first.close();
		}
	}

	@Test
	public void shouldReleaseStoreLockWhenHandlerCloses() {
		Map<String, String> params = externalIdentityParameters();
		XmlPersistenceHandler first = newHandler();
		first.initialize(params);
		XmlPersistenceHandler second = newHandler();
		first.close();
		assertDoesNotThrow(() -> second.initialize(params));
	}

	@Test
	public void shouldReleasePersistenceLockWhenPrivilegeHandlerStops() throws Exception {
		PrivilegeHandler runtimeHandler = newSessionPrivilegeHandler();
		Map<String, String> params = runtimeHandler.getPersistenceHandler().getParameterMap();
		runtimeHandler.stop();

		XmlPersistenceHandler probe = newHandler();
		assertDoesNotThrow(() -> probe.initialize(params));
	}

	@Test
	public void shouldRejectWritesAfterHandlerCloses() {
		XmlPersistenceHandler handler = newHandler();
		handler.initialize(ordinaryPersistenceParameters());
		handler.close();
		assertThrows(IllegalStateException.class, handler::persist);
		assertThrows(IllegalStateException.class,
				() -> handler.addGroup(new Group("ClosedStore", Set.of(), Collections.emptyMap())));
	}

	@Test
	public void shouldExcludeSecondProcessFromStore() throws Exception {
		XmlPersistenceHandler holder = newHandler();
		holder.initialize(ordinaryPersistenceParameters());
		Process process = new ProcessBuilder(Path.of(System.getProperty("java.home"), "bin", "java").toString(),
				"-cp", System.getProperty("surefire.test.class.path", System.getProperty("java.class.path")),
				XmlPersistenceHandlerTest.class.getName(), "store-lock-probe", this.externalBasePath.toString())
				.redirectErrorStream(true)
				.start();
		try {
			assertTrue(process.waitFor(15, TimeUnit.SECONDS), "Lock probe process must terminate promptly");
			String output = new String(process.getInputStream().readAllBytes());
			assertEquals(0, process.exitValue(), output);
			assertTrue(output.contains("STORE_LOCK_REJECTED"), output);
		} finally {
			if (process.isAlive())
				process.destroyForcibly();
			holder.close();
		}
	}

	@Test
	public void shouldReloadExternalIdentityAfterAbruptWriterExit() throws Exception {
		String subject = "abrupt-exit-" + UUID.randomUUID();
		String username = "abrupt-exit-user-" + UUID.randomUUID();
		Process process = new ProcessBuilder(Path.of(System.getProperty("java.home"), "bin", "java").toString(),
				"-cp", System.getProperty("surefire.test.class.path", System.getProperty("java.class.path")),
				XmlPersistenceHandlerTest.class.getName(), "store-crash-write", this.externalBasePath.toString(), subject,
				username)
				.redirectErrorStream(true)
				.start();
		try {
			assertTrue(process.waitFor(15, TimeUnit.SECONDS), "Crash-writer process must terminate promptly");
			String output = new String(process.getInputStream().readAllBytes());
			assertEquals(0, process.exitValue(), output);
			assertTrue(output.contains("STORE_CRASH_COMMITTED"), output);
		} finally {
			if (process.isAlive())
				process.destroyForcibly();
		}

		XmlPersistenceHandler reader = newExternalIdentityHandler();
		try {
			ExternalIdentity identity = new ExternalIdentity("https://issuer.example", subject, false, null);
			User restored = reader.getUserById(findUserIdForIdentity(reader, identity));
			assertNotNull(restored);
			assertEquals(username, restored.getUsername());
		} finally {
			reader.close();
		}
	}

	public static void main(String[] args) throws Exception {
		if (args.length == 4 && "store-crash-write".equals(args[0])) {
			Map<String, String> params = new HashMap<>();
			params.put(PARAM_BASE_PATH, args[1]);
			params.put(PARAM_USERS_FILE, "PrivilegeUsers.xml");
			params.put(PARAM_GROUPS_FILE, "PrivilegeGroups.xml");
			params.put(PARAM_ROLES_FILE, "PrivilegeRoles.xml");
			params.put(PARAM_EXTERNAL_IDENTITIES_ENABLED, "true");
			XmlPersistenceHandler handler = new XmlPersistenceHandler();
			handler.initialize(params);
			ExternalIdentity identity = new ExternalIdentity("https://issuer.example", args[2], false, null);
			handler.createOrResolveExternalIdentity(newExternalCandidate(args[3], identity));
			System.out.println("STORE_CRASH_COMMITTED");
			System.out.flush();
			Runtime.getRuntime().halt(0);
		}
		if (args.length != 2 || !"store-lock-probe".equals(args[0]))
			return;
		Map<String, String> params = new HashMap<>();
		params.put(PARAM_BASE_PATH, args[1]);
		params.put(PARAM_USERS_FILE, "PrivilegeUsers.xml");
		params.put(PARAM_GROUPS_FILE, "PrivilegeGroups.xml");
		params.put(PARAM_ROLES_FILE, "PrivilegeRoles.xml");
		XmlPersistenceHandler handler = new XmlPersistenceHandler();
		try {
			handler.initialize(params);
			System.out.println("STORE_LOCK_ACQUIRED");
		} catch (PrivilegeException expected) {
			System.out.println("STORE_LOCK_REJECTED");
		} finally {
			handler.close();
		}
	}

	@Test
	public void shouldPersistStableUserBindingAndIdentifyLegacySessionStubs() throws Exception {
		Map<String, String> params = externalIdentityParameters();
		params.put(PARAM_PERSIST_SESSIONS, "true");
		params.put(PARAM_SESSIONS_FILE, "ExternalIdentitySessions.xml");
		PrivilegeHandler sessionHandler = newSessionPrivilegeHandler();
		Certificate certificate = sessionHandler.authenticate("admin", "admin".toCharArray(), false);
		XmlPersistenceHandler handler = newHandler();
		handler.initialize(params);
		try {
			handler.addSession(certificate);
			handler.persist();
			CertificateStub stub = handler.getAllSessions().getFirst();
			assertEquals(certificate.getUserId(), stub.getUserId());
			assertEquals(certificate.getAuthorizationVersion(), stub.getAuthorizationVersion());
		} finally {
			handler.close();
			sessionHandler.invalidate(certificate);
			sessionHandler.stop();
		}

		XmlPersistenceHandler reloaded = newHandler();
		reloaded.initialize(params);
		try {
			CertificateStub stub = reloaded.getAllSessions().getFirst();
			assertEquals(certificate.getUserId(), stub.getUserId());
			assertEquals(certificate.getAuthorizationVersion(), stub.getAuthorizationVersion());
		} finally {
			reloaded.close();
		}

		Path sessionsFile = this.externalBasePath.resolve("ExternalIdentitySessions.xml");
		String oldFormat = Files.readString(sessionsFile)
				.replaceAll(" userId=\"[^\"]*\"", "")
				.replaceAll(" authorizationVersion=\"[^\"]*\"", "");
		Files.writeString(sessionsFile, oldFormat);

		XmlPersistenceHandler legacy = newHandler();
		legacy.initialize(params);
		try {
			CertificateStub legacyStub = legacy.getAllSessions().getFirst();
			assertNull(legacyStub.getUserId());
			assertEquals(-1, legacyStub.getAuthorizationVersion());
		} finally {
			legacy.close();
		}
	}

	@Test
	public void shouldDiscardPersistedSessionWhenUsernameIsReassigned() throws Exception {
		PrivilegeHandler sessionHandler = newSessionPrivilegeHandler();
		Certificate oldSession = sessionHandler.authenticate("admin", "admin".toCharArray(), false);
		assertNotNull(oldSession.getAuthToken());
		assertNotNull(sessionHandler.validate(oldSession.getAuthToken()));
		XmlPersistenceHandler persistenceHandler = newHandler();
		Map<String, String> params = externalIdentityParameters();
		params.put(PARAM_PERSIST_SESSIONS, "true");
		params.put(PARAM_SESSIONS_FILE, "ReassignedUserSessions.xml");
		persistenceHandler.initialize(params);
		try {
			User original = persistenceHandler.getUserById(oldSession.getUserId());
			assertNotNull(original);
			persistenceHandler.addSession(oldSession);
			persistenceHandler.removeUserById(original.getUserId());
			User replacement = new User("replacement-user-id", original.getUsername(), original.getPasswordCrypt(),
					original.getFirstname(), original.getLastname(), original.getUserState(), original.getGroups(),
					original.getRoles(), original.getLocale(), original.getProperties(),
					original.isPasswordChangeRequested(), original.getHistory());
			persistenceHandler.addUser(replacement);
			persistenceHandler.persist();
			persistenceHandler.reload();
			assertEquals(1, persistenceHandler.getAllSessions().size());

			assertTrue(sessionHandler.invalidate(oldSession));
			DefaultPrivilegeHandler defaultHandler = (DefaultPrivilegeHandler) sessionHandler;
			setField(defaultHandler, "persistenceHandler", persistenceHandler);
			setField(defaultHandler, "persistSessions", true);
			invokeLoadSessions(defaultHandler);

			assertTrue(persistenceHandler.getAllSessions().isEmpty(),
					"The persisted session must be discarded rather than restored by username");
			assertThrows(NotAuthenticatedException.class, () -> sessionHandler.validate(oldSession.getAuthToken()),
					"A stale session must not authenticate as the replacement user");
		} finally {
			persistenceHandler.close();
			sessionHandler.stop();
		}
	}

	@Test
	public void shouldIssueExternalIdentitySessionsOnlyForEffectiveRoles() throws Exception {
		PrivilegeHandler handler = newSessionPrivilegeHandler(true);
		try {
			ExternalIdentity identity = new ExternalIdentity("https://idp.example", "subject-roles", false, null);
			User registered = handler.registerExternalIdentity(newExternalCandidate("oidc-roles", identity));
			String userId = registered.getUserId();

			ExternalIdentityPendingException pending = assertThrows(ExternalIdentityPendingException.class,
					() -> handler.authenticateExternalIdentity(userId, Set.of(), "test", false));
			assertEquals(userId, pending.getUserId());

			Certificate first = handler.authenticateExternalIdentity(userId, Set.of("AppUser"), "test", false);
			assertEquals(Set.of("AppUser"), first.getUserRoles());
			assertNotNull(handler.validate(first.getAuthToken()));

			Certificate unchanged = handler.authenticateExternalIdentity(userId, Set.of("AppUser"), "test", false);
			assertNotNull(handler.validate(first.getAuthToken()), "Unchanged roles must not revoke sessions");

			Certificate changed = handler.authenticateExternalIdentity(userId, Set.of("MyRole"), "test", false);
			assertEquals(Set.of("MyRole"), changed.getUserRoles());
			assertThrows(NotAuthenticatedException.class, () -> handler.validate(first.getAuthToken()),
					"Changed mapped roles must revoke existing sessions");
			assertThrows(NotAuthenticatedException.class, () -> handler.validate(unchanged.getAuthToken()));

			User current = handler.updateExternalIdentity(userId, identity.withRoleOverride(Set.of()));
			assertThrows(NotAuthenticatedException.class, () -> handler.validate(changed.getAuthToken()),
					"A manual override must revoke existing sessions");
			assertThrows(ExternalIdentityPendingException.class,
					() -> handler.authenticateExternalIdentity(userId, Set.of("MyRole"), "test", false),
					"An empty manual override must take precedence over mapped roles");

			current = handler.updateExternalIdentity(userId,
					current.getExternalIdentity().withRoleOverride(Set.of("AppUser")));
			Certificate overridden = handler.authenticateExternalIdentity(userId, Set.of("MyRole"), "test", false);
			assertEquals(Set.of("AppUser"), overridden.getUserRoles());

			current = handler.updateExternalIdentity(userId, current.getExternalIdentity().clearRoleOverride());
			assertThrows(NotAuthenticatedException.class, () -> handler.validate(overridden.getAuthToken()));
			assertEquals(Set.of("MyRole"),
					handler.authenticateExternalIdentity(userId, Set.of("MyRole"), "test", false).getUserRoles());

			handler.updateExternalIdentity(userId, current.getExternalIdentity().withBlocked(true));
			AccessDeniedException blocked = assertThrows(AccessDeniedException.class,
					() -> handler.authenticateExternalIdentity(userId, Set.of("MyRole"), "test", false));
			assertFalse(blocked instanceof ExternalIdentityPendingException, "A blocked identity is not pending");
		} finally {
			handler.stop();
		}
	}

	@Test
	public void shouldRejectUnknownMappedRolesAndLocalUsersForExternalAuthentication() throws Exception {
		PrivilegeHandler handler = newSessionPrivilegeHandler(true);
		try {
			ExternalIdentity identity = new ExternalIdentity("https://idp.example", "subject-unknown", false, null);
			String userId = handler.registerExternalIdentity(newExternalCandidate("oidc-unknown", identity))
					.getUserId();
			assertThrows(AccessDeniedException.class,
					() -> handler.authenticateExternalIdentity(userId, Set.of("DoesNotExist"), "test", false));

			Certificate admin = handler.authenticate("admin", "admin".toCharArray(), false);
			assertThrows(AccessDeniedException.class,
					() -> handler.authenticateExternalIdentity(admin.getUserId(), Set.of("AppUser"), "test", false),
					"A local account must never be authenticated as an external identity");
			handler.invalidate(admin);
		} finally {
			handler.stop();
		}
	}

	@Test
	public void shouldRejectPrePopulatedMappedRolesOnExternalIdentityRegistration() {
		XmlPersistenceHandler handler = newExternalIdentityHandler();
		try {
			ExternalIdentity identity = new ExternalIdentity("https://issuer.example", "pre-mapped-roles", false, null)
					.withMappedRoles(Set.of("AppUser"));
			assertThrows(IllegalArgumentException.class,
					() -> handler.createOrResolveExternalIdentity(newExternalCandidate("oidc-pre-mapped", identity)));
			assertTrue(handler.getAllUsers()
					.stream()
					.noneMatch(user -> identity.hasSameBinding(user.getExternalIdentity())));
		} finally {
			handler.close();
		}
	}

	@Test
	public void shouldRevalidateUnchangedExternalIdentityRoles() {
		XmlPersistenceHandler handler = newExternalIdentityHandler();
		try {
			ExternalIdentity identity = new ExternalIdentity("https://issuer.example", "removed-role", false, null);
			User registered = handler.createOrResolveExternalIdentity(newExternalCandidate("oidc-removed-role", identity));
			User mapped = handler.applyExternalIdentityRoles(registered.getUserId(), Set.of("AppUser"));
			handler.removeRole("AppUser");

			assertThrows(IllegalArgumentException.class,
					() -> handler.applyExternalIdentityRoles(mapped.getUserId(), Set.of("AppUser")));
		} finally {
			handler.close();
		}
	}

	@Test
	public void shouldApplyPrivilegeChecksToExternalIdentityAdministration() throws Exception {
		PrivilegeHandler handler = newSessionPrivilegeHandler(true);
		try {
			ExternalIdentity identity = new ExternalIdentity("https://idp.example", "admin-controls", false, null);
			String userId = handler.registerExternalIdentity(newExternalCandidate("oidc-admin-controls", identity))
					.getUserId();
			Certificate viewer = handler.authenticateExternalIdentity(userId, Set.of("AppUser"), "test", false);
			Certificate admin = handler.authenticate("admin", "admin".toCharArray(), false);

			assertThrows(AccessDeniedException.class, () -> handler.getExternalIdentities(viewer));
			assertThrows(AccessDeniedException.class, () -> handler.getExternalIdentity(viewer, userId));
			assertThrows(AccessDeniedException.class,
					() -> handler.updateExternalIdentity(viewer, userId, identity.withBlocked(true)));

			assertEquals(userId, handler.getExternalIdentity(admin, userId).getUserId());
			assertTrue(handler.getExternalIdentities(admin).stream().anyMatch(user -> user.getUserId().equals(userId)));
			User overridden = handler.updateExternalIdentity(admin, userId, identity.withRoleOverride(Set.of()));
			assertTrue(overridden.getRoles().isEmpty());
			assertEquals(Set.of("AppUser"), overridden.getExternalIdentity().mappedRoles());
			assertThrows(NotAuthenticatedException.class, () -> handler.validate(viewer.getAuthToken()));

			User cleared = handler.updateExternalIdentity(admin, userId,
					overridden.getExternalIdentity().clearRoleOverride());
			assertEquals(Set.of("AppUser"), cleared.getRoles(), "Clearing an override restores saved mapped roles");
			assertThrows(NotAuthenticatedException.class, () -> handler.validate(viewer.getAuthToken()));
			handler.invalidate(admin);
		} finally {
			handler.stop();
		}
	}

	@Test
	public void shouldRejectSessionsAfterExternalIdentityWriteFailure() throws Exception {
		PrivilegeHandler handler = newSessionPrivilegeHandler(true);
		try {
			ExternalIdentity identity = new ExternalIdentity("https://issuer.example", "write-failure-subject", false,
					null);
			User registered = handler.registerExternalIdentity(newExternalCandidate("oidc-write-failure", identity));
			Certificate session = handler.authenticateExternalIdentity(registered.getUserId(), Set.of("AppUser"),
					"test", false);
			XmlPersistenceHandler persistence = (XmlPersistenceHandler) handler.getPersistenceHandler();
			Path usersFile = this.externalBasePath.resolve("authentication/PrivilegeUsers.xml");
			Path backupFile = usersFile.resolveSibling("PrivilegeUsers.xml.write-failure-backup");
			Files.move(usersFile, backupFile);
			Files.createDirectory(usersFile);
			Files.writeString(usersFile.resolve("prevent-replacement"), "block atomic replacement");
			try {
				ExternalIdentity blocked = registered.getExternalIdentity().withBlocked(true);
				assertThrows(RuntimeException.class,
						() -> persistence.updateExternalIdentity(registered.getUserId(), blocked));
				assertThrows(RuntimeException.class, () -> persistence.getUserById(registered.getUserId()),
						"User lookups must fail after the store reports an uncertain durable write");
				assertThrows(RuntimeException.class, () -> handler.validate(session.getAuthToken()),
						"A session must not retain stale authorization after an uncertain write");
			} finally {
				Files.deleteIfExists(usersFile.resolve("prevent-replacement"));
				Files.deleteIfExists(usersFile);
				Files.move(backupFile, usersFile);
			}
		} finally {
			handler.stop();
		}
	}

	@Test
	public void shouldPersistSessionUpsertsAcrossReloadAndRejectClosedHandler() throws Exception {
		Map<String, String> params = ordinaryPersistenceParameters();
		params.put(PARAM_SESSIONS_FILE, "sessions.xml");
		params.put(PARAM_PERSIST_SESSIONS, "true");
		XmlPersistenceHandler handler = newHandler();
		handler.initialize(params);
		Certificate certificate = this.privilegeHandler.authenticate("admin", "admin".toCharArray(), false);
		var insertedLastAccess = certificate.getLastAccess();
		var updatedLastAccess = insertedLastAccess.plusMinutes(2);

		try {
			handler.updateSession(certificate);
			assertEquals(1, handler.getAllSessions().size());
			assertEquals(insertedLastAccess, handler.getAllSessions().get(0).getLastAccess());

			var replacedLastAccess = insertedLastAccess.plusMinutes(1);
			certificate.setLastAccess(replacedLastAccess);
			handler.addSession(certificate);
			assertEquals(1, handler.getAllSessions().size());
			assertEquals(replacedLastAccess, handler.getAllSessions().get(0).getLastAccess());
			assertTrue(handler.persist());

			certificate.setLastAccess(updatedLastAccess);
			handler.updateSession(certificate);
			assertTrue(handler.persist());
			handler.close();
			assertThrows(IllegalStateException.class, () -> handler.addSession(certificate));
			assertThrows(IllegalStateException.class, () -> handler.updateSession(certificate));
		} finally {
			handler.close();
		}

		XmlPersistenceHandler reloaded = newHandler();
		reloaded.initialize(params);
		try {
			assertEquals(1, reloaded.getAllSessions().size());
			assertEquals(updatedLastAccess.truncatedTo(ChronoUnit.MILLIS),
					reloaded.getAllSessions().get(0).getLastAccess());
		} finally {
			reloaded.close();
		}
	}

	@Test
	public void shouldIgnoreSessionUpsertsWhenPersistenceIsDisabled() throws Exception {
		XmlPersistenceHandler handler = newHandler();
		handler.initialize(ordinaryPersistenceParameters());
		Certificate certificate = this.privilegeHandler.authenticate("admin", "admin".toCharArray(), false);
		try {
			handler.addSession(certificate);
			handler.updateSession(certificate);
			assertTrue(handler.getAllSessions().isEmpty());
			assertFalse(handler.persist());
		} finally {
			handler.close();
		}
	}

	@Test
	public void shouldPersistLocalIdentityBindingsAndRevocationReservations() throws Exception {
		XmlPersistenceHandler handler = newExternalIdentityHandler();
		ExternalIdentityBinding first = new ExternalIdentityBinding("https://idp.example", "Subject");
		ExternalIdentityBinding caseVariant = new ExternalIdentityBinding("https://idp.example", "subject");
		String localUserId;
		try {
			User local = handler.getUser("admin");
			localUserId = local.getUserId();
			long authorizationVersion = local.getAuthorizationVersion();
			Set<String> localRoles = local.getRoles();
			Set<String> localGroups = local.getGroups();

			User linked = handler.linkLocalIdentity(localUserId, first);
			linked = handler.linkLocalIdentity(localUserId, caseVariant);
			assertEquals(Set.of(first, caseVariant), linked.getLocalIdentityBindings());
			assertEquals(authorizationVersion + 2, linked.getAuthorizationVersion());
			assertEquals(localRoles, linked.getRoles());
			assertEquals(localGroups, linked.getGroups());
			assertSame(linked, handler.getUserByIdentityBinding(first));
			assertThrows(IllegalStateException.class, () -> handler.createOrResolveExternalIdentity(
					newExternalCandidate("linked-remote", new ExternalIdentity(first.issuer(), first.subject(), false, null))));

			handler.unlinkLocalIdentity(localUserId, first);
			assertNull(handler.getUserByIdentityBinding(first));
			assertEquals(localUserId, handler.getIdentityReservation(first).ownerUserId());
		} finally {
			handler.close();
		}

		XmlPersistenceHandler restarted = newHandler();
		try {
			restarted.initialize(externalIdentityParameters());
			User local = restarted.getUserById(localUserId);
			assertEquals(Set.of(caseVariant), local.getLocalIdentityBindings());
			assertEquals(localUserId, restarted.getIdentityReservation(first).ownerUserId());
			assertThrows(IllegalStateException.class, () -> restarted.createOrResolveExternalIdentity(
					newExternalCandidate("reserved-remote", new ExternalIdentity(first.issuer(), first.subject(), false, null))));

			restarted.linkLocalIdentity(localUserId, first);
			restarted.unlinkLocalIdentity(localUserId, first);
			restarted.releaseIdentityReservation(first, localUserId);
			assertNull(restarted.getIdentityReservation(first));

			User remote = restarted.createOrResolveExternalIdentity(
					newExternalCandidate("released-remote", new ExternalIdentity(first.issuer(), first.subject(), false, null)));
			restarted.removeUserById(remote.getUserId());
			restarted.persist();
			restarted.reload();
			assertNull(restarted.getUserByIdentityBinding(first));
			assertEquals(remote.getUserId(), restarted.getIdentityReservation(first).ownerUserId(),
					"Deleting a user must not implicitly release its identity reservation");
		} finally {
			restarted.close();
		}
	}

	@Test
	public void shouldFailClosedAfterLocalIdentityUsersFileWriteFails() throws Exception {
		XmlPersistenceHandler handler = newExternalIdentityHandler();
		Path temporary = this.externalBasePath.resolve("PrivilegeUsers.xml.tmp");
		try {
			Files.createDirectory(temporary);
			Files.writeString(temporary.resolve("blocker"), "not a file");
			User local = handler.getUser("admin");
			assertThrows(PrivilegeException.class, () -> handler.linkLocalIdentity(local.getUserId(),
					new ExternalIdentityBinding("https://idp.example", "write-failure")));
			assertThrows(IllegalStateException.class, () -> handler.getUserById(local.getUserId()),
					"After an uncertain users-file write, the store must fail closed");
		} finally {
			Files.deleteIfExists(temporary.resolve("blocker"));
			Files.deleteIfExists(temporary);
			handler.close();
		}
	}

	@Test
	public void shouldSerializeConcurrentLocalIdentityClaims() throws Exception {
		XmlPersistenceHandler handler = newExternalIdentityHandler();
		User secondOwner = new User("binding-owner-2", "binding-owner-2", null, "Local", "Owner",
				UserState.ENABLED, Set.of(), Set.of(), Locale.ROOT, Map.of(), false, UserHistory.EMPTY);
		handler.addUser(secondOwner);
		String firstOwnerId = handler.getUser("admin").getUserId();
		ExternalIdentityBinding binding = new ExternalIdentityBinding("https://idp.example", "concurrent-subject");
		CountDownLatch ready = new CountDownLatch(2);
		CountDownLatch start = new CountDownLatch(1);
		ExecutorService executor = Executors.newFixedThreadPool(2);
		try {
			Future<Boolean> first = executor.submit(() -> tryLinkLocal(handler, ready, start, firstOwnerId, binding));
			Future<Boolean> second = executor.submit(
					() -> tryLinkLocal(handler, ready, start, secondOwner.getUserId(), binding));
			assertTrue(ready.await(10, TimeUnit.SECONDS), "Both local account owners must be ready");
			start.countDown();
			assertNotEquals(first.get(10, TimeUnit.SECONDS), second.get(10, TimeUnit.SECONDS),
					"Exactly one local account must claim the verified pair");
			User owner = handler.getUserByIdentityBinding(binding);
			assertNotNull(owner);
			assertTrue(Set.of(firstOwnerId, secondOwner.getUserId()).contains(owner.getUserId()));
		} finally {
			start.countDown();
			executor.shutdownNow();
			try {
				assertTrue(executor.awaitTermination(10, TimeUnit.SECONDS), "Local identity claimants must terminate");
			} finally {
				handler.close();
			}
		}
	}

	@Test
	public void shouldRejectDuplicateLocalIdentityBindingsOnLoad() throws Exception {
		XmlPersistenceHandler handler = newExternalIdentityHandler();
		try {
			User local = handler.getUser("admin");
			handler.linkLocalIdentity(local.getUserId(), new ExternalIdentityBinding("https://idp.example", "duplicate"));
		} finally {
			handler.close();
		}

		Path usersFile = this.externalBasePath.resolve("PrivilegeUsers.xml");
		String xml = Files.readString(usersFile);
		int entryStart = xml.indexOf("<" + LOCAL_IDENTITY_BINDING);
		assertTrue(entryStart >= 0, "A local binding must be serialized");
		int entryEnd = xml.indexOf("/>", entryStart) + 2;
		assertTrue(entryEnd > entryStart, "The local binding must be an empty XML element");
		String entry = xml.substring(entryStart, entryEnd);
		Files.writeString(usersFile, xml.substring(0, entryStart) + entry + entry + xml.substring(entryEnd));

		assertThrows(RuntimeException.class, () -> {
			XmlPersistenceHandler invalid = newHandler();
			try {
				invalid.initialize(externalIdentityParameters());
			} finally {
				invalid.close();
			}
		});
	}

	@Test
	public void shouldMigrateLegacyRemoteIdentityIntoReservationRegistry() throws Exception {
		XmlPersistenceHandler handler = newExternalIdentityHandler();
		ExternalIdentityBinding binding = new ExternalIdentityBinding("https://idp.example", "legacy-remote");
		String remoteUserId;
		try {
			User remote = handler.createOrResolveExternalIdentity(
					newExternalCandidate("legacy-remote", new ExternalIdentity(binding.issuer(), binding.subject(), false, null)));
			remoteUserId = remote.getUserId();
		} finally {
			handler.close();
		}

		Path usersFile = this.externalBasePath.resolve("PrivilegeUsers.xml");
		String xml = Files.readString(usersFile);
		int reservationsStart = xml.indexOf("<" + IDENTITY_RESERVATIONS);
		int reservationsEnd = xml.indexOf("</" + IDENTITY_RESERVATIONS + ">", reservationsStart)
				+ ("</" + IDENTITY_RESERVATIONS + ">").length();
		assertTrue(reservationsStart >= 0 && reservationsEnd > reservationsStart);
		Files.writeString(usersFile,
				xml.substring(0, reservationsStart) + xml.substring(reservationsEnd));

		XmlPersistenceHandler migrated = newHandler();
		try {
			migrated.initialize(externalIdentityParameters());
			assertEquals(remoteUserId, migrated.getIdentityReservation(binding).ownerUserId());
			assertEquals(remoteUserId, migrated.getUserByIdentityBinding(binding).getUserId());
		} finally {
			migrated.close();
		}
	}

	@Test
	public void shouldAuthenticateLinkedIdentityAsLocalUserAndRevokeAfterUnlink() throws Exception {
		PrivilegeHandler handler = newSessionPrivilegeHandler(true);
		ExternalIdentityBinding binding = new ExternalIdentityBinding("https://idp.example", "local-login");
		try {
			Certificate original = handler.authenticate("admin", "admin".toCharArray(), false);
			String userId = original.getUserId();
			Set<String> localRoles = original.getUserRoles();
			Set<String> localGroups = original.getUserGroups();

			char[] confirmationPassword = "admin".toCharArray();
			handler.reauthenticateLocalAccount(original, confirmationPassword);
			assertArrayEquals(new char[confirmationPassword.length], confirmationPassword,
					"Password confirmation must clear the supplied character array");

			handler.linkLocalIdentity(original, binding);
			assertThrows(PrivilegeException.class, () -> handler.validate(original),
					"Linking must revoke the initiating local session");

			Certificate linked = handler.authenticateLinkedIdentity(binding, "test", false);
			assertEquals(userId, linked.getUserId());
			assertEquals(localRoles, linked.getUserRoles());
			assertEquals(localGroups, linked.getUserGroups());
			assertEquals(UserState.ENABLED, linked.getUserState());
			assertEquals(List.of(binding), handler.getLocalIdentityBindings(linked));

			char[] wrongPassword = "wrong".toCharArray();
			assertThrows(PrivilegeException.class,
					() -> handler.unlinkLocalIdentity(linked, binding, wrongPassword));
			assertArrayEquals(new char[wrongPassword.length], wrongPassword,
					"Failed password confirmation must clear the supplied character array");
			assertEquals(List.of(binding), handler.getLocalIdentityBindings(linked),
					"A failed confirmation must not unlink the identity");

			char[] unlinkPassword = "admin".toCharArray();
			handler.unlinkLocalIdentity(linked, binding, unlinkPassword);
			assertArrayEquals(new char[unlinkPassword.length], unlinkPassword);
			assertThrows(PrivilegeException.class, () -> handler.validate(linked),
					"Unlinking must revoke the linked session");
			assertThrows(AccessDeniedException.class,
					() -> handler.authenticateLinkedIdentity(binding, "test", false));

			Certificate administrator = handler.authenticate("admin", "admin".toCharArray(), false);
			assertEquals(userId, handler.releaseLocalIdentityReservation(administrator, binding));
			assertNull(handler.getPersistenceHandler().getIdentityReservation(binding));
		} finally {
			handler.stop();
		}
	}

	@Test
	public void shouldRejectDisabledAndRolelessLinkedUsers() throws Exception {
		PrivilegeHandler handler = newSessionPrivilegeHandler(true);
		try {
			User roleless = new User("roleless-linked", "roleless-linked", null, "Roleless", "User",
					UserState.ENABLED, Set.of(), Set.of(), Locale.ROOT, Map.of(), false, UserHistory.EMPTY);
			handler.getPersistenceHandler().addUser(roleless);
			ExternalIdentityBinding rolelessBinding = new ExternalIdentityBinding("https://idp.example", "roleless");
			handler.getPersistenceHandler().linkLocalIdentity(roleless.getUserId(), rolelessBinding);
			assertThrows(AccessDeniedException.class,
					() -> handler.authenticateLinkedIdentity(rolelessBinding, "test", false));

			User disabled = new User("disabled-linked", "disabled-linked", null, "Disabled", "User",
					UserState.DISABLED, Set.of(), Set.of("AppUser"), Locale.ROOT, Map.of(), false, UserHistory.EMPTY);
			handler.getPersistenceHandler().addUser(disabled);
			ExternalIdentityBinding disabledBinding = new ExternalIdentityBinding("https://idp.example", "disabled");
			handler.getPersistenceHandler().linkLocalIdentity(disabled.getUserId(), disabledBinding);
			assertThrows(AccessDeniedException.class,
					() -> handler.authenticateLinkedIdentity(disabledBinding, "test", false));
		} finally {
			handler.stop();
		}
	}

	@Test
	public void shouldNotIssueAValidCertificateWhenUnlinkRacesLinkedAuthentication() throws Exception {
		PrivilegeHandler handler = newSessionPrivilegeHandler(true);
		ExternalIdentityBinding binding = new ExternalIdentityBinding("https://idp.example", "racing-unlink");
		ExecutorService executor = Executors.newFixedThreadPool(2);
		CountDownLatch ready = new CountDownLatch(2);
		CountDownLatch start = new CountDownLatch(1);
		try {
			Certificate local = handler.authenticate("admin", "admin".toCharArray(), false);
			handler.linkLocalIdentity(local, binding);
			Certificate linked = handler.authenticateLinkedIdentity(binding, "test", false);

			Future<Certificate> authentication = executor.submit(() -> {
				ready.countDown();
				start.await();
				try {
					return handler.authenticateLinkedIdentity(binding, "race", false);
				} catch (AccessDeniedException expected) {
					return null;
				}
			});
			Future<Boolean> unlink = executor.submit(() -> {
				ready.countDown();
				start.await();
				handler.unlinkLocalIdentity(linked, binding, "admin".toCharArray());
				return true;
			});
			assertTrue(ready.await(10, TimeUnit.SECONDS));
			start.countDown();
			assertTrue(unlink.get(10, TimeUnit.SECONDS));
			Certificate racedCertificate = authentication.get(10, TimeUnit.SECONDS);
			assertNull(handler.getPersistenceHandler().getUserByIdentityBinding(binding));
			if (racedCertificate != null)
				assertThrows(PrivilegeException.class, () -> handler.validate(racedCertificate),
						"Any certificate issued before unlink commits must be revoked by the unlink");
		} finally {
			start.countDown();
			executor.shutdownNow();
			assertTrue(executor.awaitTermination(10, TimeUnit.SECONDS));
			handler.stop();
		}
	}

	private static void copyModelFixtures(Path destination) throws Exception {
		for (String file : List.of("PrivilegeUsers.xml", "PrivilegeGroups.xml", "PrivilegeRoles.xml"))
			Files.copy(Path.of(SRC_TEST_RESOURCES_CONFIG, file), destination.resolve(file));
	}

	private PrivilegeHandler newSessionPrivilegeHandler() throws Exception {
		return newSessionPrivilegeHandler(false);
	}

	private PrivilegeHandler newSessionPrivilegeHandler(boolean externalIdentities) throws Exception {
		Path authPath = Files.createDirectory(this.externalBasePath.resolve("authentication"));
		copyModelFixtures(authPath);
		String config = Files.readString(Path.of(SRC_TEST_RESOURCES_CONFIG, "PrivilegeConfig.xml"))
				.replace("target/${target}", authPath.toAbsolutePath().toString())
				.replace("name=\"persistSessions\" value=\"true\"", "name=\"persistSessions\" value=\"false\"");
		if (externalIdentities)
			config = config.replace("<Parameter name=\"tokensXmlFile\" value=\"PrivilegeTokens.xml\"/>",
					"<Parameter name=\"tokensXmlFile\" value=\"PrivilegeTokens.xml\"/>\n"
							+ "<Parameter name=\"" + PARAM_EXTERNAL_IDENTITIES_ENABLED + "\" value=\"true\"/>");
		Path configFile = authPath.resolve("PrivilegeConfig.xml");
		Files.writeString(configFile, config);
		return new PrivilegeInitializer(true, executorService).initializeFromXml(configFile.toFile());
	}

	private static boolean tryCreate(XmlPersistenceHandler handler, CountDownLatch ready, CountDownLatch start,
			String username, ExternalIdentity identity) throws InterruptedException {
		ready.countDown();
		start.await();
		try {
			handler.createOrResolveExternalIdentity(newExternalCandidate(username, identity));
			return true;
		} catch (IllegalStateException expected) {
			return false;
		}
	}

	private static boolean tryLinkLocal(XmlPersistenceHandler handler, CountDownLatch ready, CountDownLatch start,
			String userId, ExternalIdentityBinding binding) throws InterruptedException {
		ready.countDown();
		start.await();
		try {
			handler.linkLocalIdentity(userId, binding);
			return true;
		} catch (IllegalStateException expected) {
			return false;
		}
	}

	private static boolean tryAddLocalUser(XmlPersistenceHandler handler, CountDownLatch ready, CountDownLatch start,
			String username) throws InterruptedException {
		ready.countDown();
		start.await();
		try {
			handler.addUser(new User("local-id", username, null, "Local", "User", UserState.ENABLED, Set.of(), Set.of(),
					Locale.ROOT, Map.of(), false, UserHistory.EMPTY));
			return true;
		} catch (IllegalStateException expected) {
			return false;
		}
	}

	private static User newExternalCandidate(String username, ExternalIdentity identity) {
		return new User(null, username, null, "External", "User", UserState.REMOTE, Set.of(), Set.of(), Locale.ROOT,
				Map.of(), false, UserHistory.EMPTY, identity, 0);
	}

	private XmlPersistenceHandler newExternalIdentityHandler() {
		XmlPersistenceHandler handler = newHandler();
		handler.initialize(externalIdentityParameters());
		return handler;
	}

	private XmlPersistenceHandler newHandler() {
		XmlPersistenceHandler handler = new XmlPersistenceHandler();
		this.openedHandlers.add(handler);
		return handler;
	}

	private Map<String, String> externalIdentityParameters() {
		Map<String, String> params = ordinaryPersistenceParameters();
		params.put(PARAM_EXTERNAL_IDENTITIES_ENABLED, "true");
		return params;
	}

	private Map<String, String> ordinaryPersistenceParameters() {
		Map<String, String> params = new HashMap<>();
		params.put(PARAM_BASE_PATH, this.externalBasePath.toString());
		params.put(PARAM_USERS_FILE, "PrivilegeUsers.xml");
		params.put(PARAM_GROUPS_FILE, "PrivilegeGroups.xml");
		params.put(PARAM_ROLES_FILE, "PrivilegeRoles.xml");
		return params;
	}

	private static String findUserIdForIdentity(XmlPersistenceHandler handler, ExternalIdentity identity) {
		return handler.getAllUsers()
				.stream()
				.filter(user -> user.getExternalIdentity() != null
						&& user.getExternalIdentity().hasSameBinding(identity))
				.map(User::getUserId)
				.findFirst()
				.orElseThrow(() -> new AssertionError("External identity was not persisted"));
	}

	private static void setField(Object target, String fieldName, Object value) throws Exception {
		java.lang.reflect.Field field = DefaultPrivilegeHandler.class.getDeclaredField(fieldName);
		field.setAccessible(true);
		field.set(target, value);
	}

	private static void invokeLoadSessions(DefaultPrivilegeHandler handler) throws Exception {
		java.lang.reflect.Method method = DefaultPrivilegeHandler.class.getDeclaredMethod("loadSessions");
		method.setAccessible(true);
		method.invoke(handler);
	}
}
