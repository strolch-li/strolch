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

import li.strolch.privilege.base.PrivilegeException;
import li.strolch.privilege.handler.PerElementXmlPersistenceHandler;
import li.strolch.privilege.handler.XmlPersistenceHandler;
import li.strolch.privilege.model.*;
import li.strolch.privilege.model.internal.*;
import li.strolch.privilege.xml.CertificateStubsSaxReader.CertificateStub;
import li.strolch.privilege.xml.CertificateStubsSaxWriter;
import li.strolch.privilege.xml.PrivilegeUsersSaxWriter;
import li.strolch.utils.helper.FileHelper;
import li.strolch.utils.iso8601.ISO8601;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import java.io.File;
import java.io.InputStream;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.ZonedDateTime;
import java.time.temporal.ChronoUnit;
import java.util.*;
import java.util.concurrent.*;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

import static li.strolch.privilege.helper.XmlConstants.*;
import static org.junit.jupiter.api.Assertions.*;

public class PerElementXmlPersistenceHandlerTest extends AbstractPrivilegeTest {

	private static final String TARGET_DST = PerElementXmlPersistenceHandlerTest.class.getSimpleName();
	private static final String BASE_PATH = "target/" + TARGET_DST;

	@BeforeAll
	public static void init() {
		removeConfigs(TARGET_DST);
		prepareConfigs(TARGET_DST, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");

		// Also copy PrivilegeTokens.xml for migration testing
		try {
			File srcTokens = new File(SRC_TEST_RESOURCES_CONFIG, "PrivilegeTokens.xml");
			File dstTokens = new File(BASE_PATH, "PrivilegeTokens.xml");
			if (srcTokens.exists())
				Files.copy(srcTokens.toPath(), dstTokens.toPath());
		} catch (IOException e) {
			throw new RuntimeException(e);
		}
	}

	@AfterAll
	public static void destroy() {
		removeConfigs(TARGET_DST);
	}

	@BeforeEach
	public void setup() {
		initialize(TARGET_DST, "PrivilegeConfigPerElement.xml");
	}

	@Test
	public void shouldAutoMigrateMonolithicFiles() {
		File modelDir = new File(BASE_PATH, "model");
		File stateDir = new File(BASE_PATH, "state");

		assertTrue(modelDir.exists(), "model directory should exist");
		assertTrue(stateDir.exists(), "state directory should exist");

		File usersModelDir = new File(modelDir, "users");
		File rolesModelDir = new File(modelDir, "roles");
		File groupsModelDir = new File(modelDir, "groups");
		File tokensModelDir = new File(modelDir, "tokens");

		File usersStateDir = new File(stateDir, "users");
		File tokensStateDir = new File(stateDir, "tokens");

		assertTrue(usersModelDir.exists(), "model/users should exist");
		assertTrue(rolesModelDir.exists(), "model/roles should exist");
		assertTrue(groupsModelDir.exists(), "model/groups should exist");
		assertTrue(tokensModelDir.exists(), "model/tokens should exist");
		assertTrue(usersStateDir.exists(), "state/users should exist");
		assertTrue(tokensStateDir.exists(), "state/tokens should exist");

		// Verify model files exist
		assertTrue(new File(usersModelDir, "1.xml").exists());
		assertTrue(new File(usersModelDir, "2.xml").exists());
		assertTrue(new File(usersModelDir, "3.xml").exists());

		assertTrue(new File(rolesModelDir, "PrivilegeAdmin.xml").exists());
		assertTrue(new File(rolesModelDir, "AppUser.xml").exists());

		assertTrue(new File(groupsModelDir, "GroupA.xml").exists());

		// Verify tokens migration if tokens file was present
		File tokenModelFile = new File(tokensModelDir, "50b31270-bc49-4940-97ec-d4aa0d1ad649.xml");
		if (tokenModelFile.exists()) {
			File tokenStateFile = new File(tokensStateDir, "50b31270-bc49-4940-97ec-d4aa0d1ad649.properties");
			assertTrue(tokenStateFile.exists());
		}
	}

	@Test
	public void shouldBackUpMonolithicFilesBeforeMigration() throws Exception {
		String target = "PerElementMigrationBackupTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		Map<String, byte[]> originals = new HashMap<>();
		for (String filename : List.of("PrivilegeUsers.xml", "PrivilegeGroups.xml", "PrivilegeRoles.xml")) {
			File original = new File(basePath, filename);
			originals.put(filename, Files.readAllBytes(original.toPath()));
		}

		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		try {
			handler.initialize(perElementParameters(basePath, true, true));

			File backupRoot = new File(basePath, "monolithic-backups");
			File[] backups = backupRoot.listFiles(File::isDirectory);
			assertNotNull(backups, "Migration backup directory must exist");
			assertEquals(1, backups.length, "Migration must create one unique backup directory");
			assertTrue(new File(backups[0], "manifest.properties").isFile(), "Backup manifest must be present");
			for (Map.Entry<String, byte[]> entry : originals.entrySet()) {
				File backup = new File(backups[0], entry.getKey());
				assertTrue(backup.isFile(), "Backup must contain " + entry.getKey());
				assertArrayEquals(entry.getValue(), Files.readAllBytes(backup.toPath()),
						"Backup must preserve exact bytes for " + entry.getKey());
			}
		} finally {
			handler.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldRestoreTheArchivedMonolithicStoreForRollback() throws Exception {
		String target = "PerElementMigrationRollbackTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		Map<String, byte[]> originals = new LinkedHashMap<>();
		for (String filename : List.of("PrivilegeUsers.xml", "PrivilegeGroups.xml", "PrivilegeRoles.xml")) {
			File original = new File(basePath, filename);
			originals.put(filename, Files.readAllBytes(original.toPath()));
		}
		PerElementXmlPersistenceHandler perElement = new PerElementXmlPersistenceHandler();
		XmlPersistenceHandler monolithic = new XmlPersistenceHandler();
		try {
			perElement.initialize(perElementParameters(basePath, true, true));
			perElement.close();

			File backupRoot = new File(basePath, "monolithic-backups");
			File[] backups = backupRoot.listFiles(File::isDirectory);
			assertNotNull(backups);
			assertEquals(1, backups.length);
			Properties manifest;
			try (InputStream input = Files.newInputStream(new File(backups[0], "manifest.properties").toPath())) {
				manifest = new Properties();
				manifest.load(input);
			}
			for (Map.Entry<String, byte[]> entry : originals.entrySet()) {
				String key = switch (entry.getKey()) {
					case "PrivilegeUsers.xml" -> "users";
					case "PrivilegeGroups.xml" -> "groups";
					case "PrivilegeRoles.xml" -> "roles";
					default -> throw new IllegalStateException("Unexpected source file " + entry.getKey());
				};
				Path originalPath = Path.of(manifest.getProperty("source." + key));
				assertEquals(new File(basePath, entry.getKey()).getCanonicalFile().toPath(), originalPath);
				assertFalse(Files.exists(originalPath), "Converted monolithic source should be archived");
				Path archived = backups[0].toPath().resolve(manifest.getProperty("file." + key));
				assertArrayEquals(entry.getValue(), Files.readAllBytes(archived));
				Files.copy(archived, originalPath);
			}

			monolithic.initialize(Map.of(PARAM_BASE_PATH, basePath.getAbsolutePath(),
					PARAM_EXTERNAL_IDENTITIES_ENABLED, "true", PARAM_PERSIST_SESSIONS, "true"));
			assertEquals(UserState.ENABLED, monolithic.getUser("admin").getUserState());
		} finally {
			perElement.close();
			monolithic.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldKeepMonolithicSourcesWhenBackupCannotBeCreated() throws Exception {
		String target = "PerElementMigrationBackupFailureTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		Map<String, byte[]> originals = new HashMap<>();
		for (String filename : List.of("PrivilegeUsers.xml", "PrivilegeGroups.xml", "PrivilegeRoles.xml")) {
			File original = new File(basePath, filename);
			originals.put(filename, Files.readAllBytes(original.toPath()));
		}
		Files.writeString(new File(basePath, "monolithic-backups").toPath(), "not a directory");

		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		try {
			assertThrows(PrivilegeException.class,
					() -> handler.initialize(perElementParameters(basePath, true, false)));
			for (Map.Entry<String, byte[]> entry : originals.entrySet()) {
				assertArrayEquals(entry.getValue(), Files.readAllBytes(new File(basePath, entry.getKey()).toPath()),
						"Failed backup must leave " + entry.getKey() + " untouched");
			}
			assertFalse(new File(basePath, "model/users/1.xml").exists(),
					"Migration must not write per-element users before the backup exists");
		} finally {
			handler.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldKeepBackupAndSourcesWhenMonolithicMigrationFails() throws Exception {
		String target = "PerElementMigrationParseFailureTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		File usersFile = new File(basePath, "PrivilegeUsers.xml");
		Files.writeString(usersFile.toPath(), "not valid XML");
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		try {
			assertThrows(PrivilegeException.class,
					() -> handler.initialize(perElementParameters(basePath, true, false)));
			assertTrue(usersFile.isFile(), "Failed migration must retain its source file");
			File backupRoot = new File(basePath, "monolithic-backups");
			File[] backups = backupRoot.listFiles(File::isDirectory);
			assertNotNull(backups);
			assertEquals(1, backups.length);
			assertArrayEquals(Files.readAllBytes(usersFile.toPath()),
					Files.readAllBytes(new File(backups[0], "PrivilegeUsers.xml").toPath()));
			Properties state;
			try (InputStream input = Files.newInputStream(new File(basePath, ".per-element-migration.properties").toPath())) {
				state = new Properties();
				state.load(input);
			}
			assertEquals("in-progress", state.getProperty("status"),
					"A failed conversion must never be marked complete");
			PerElementXmlPersistenceHandler withoutMigration = new PerElementXmlPersistenceHandler();
			try {
				assertThrows(PrivilegeException.class,
						() -> withoutMigration.initialize(perElementParameters(basePath, false, false)),
						"Disabling automatic migration must not load a partial conversion");
			} finally {
				withoutMigration.close();
			}
		} finally {
			handler.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldHoldExclusiveExternalIdentityStoreLockUntilClosed() {
		String target = "PerElementExternalIdentityLockTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		Map<String, String> params = perElementParameters(basePath, false, true);
		PerElementXmlPersistenceHandler first = new PerElementXmlPersistenceHandler();
		PerElementXmlPersistenceHandler competing = new PerElementXmlPersistenceHandler();
		PerElementXmlPersistenceHandler afterClose = new PerElementXmlPersistenceHandler();
		try {
			first.initialize(params);
			assertThrows(PrivilegeException.class, () -> competing.initialize(params),
					"A second process/handler must fail closed while the store is owned");
			first.close();
			afterClose.initialize(params);
		} finally {
			first.close();
			competing.close();
			afterClose.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldExcludePerElementWriterInAnotherProcess() throws Exception {
		String target = "PerElementSeparateProcessLockTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		PerElementXmlPersistenceHandler owner = new PerElementXmlPersistenceHandler();
		try {
			owner.initialize(perElementParameters(basePath, false, false));
			assertEquals(23, runLockProbe(basePath));
			owner.close();
			assertEquals(0, runLockProbe(basePath));
		} finally {
			owner.close();
			removeConfigs(target);
		}
	}

	private static int runLockProbe(File basePath) throws Exception {
		String javaExecutable = Path.of(System.getProperty("java.home"), "bin", "java").toString();
		String classpath = System.getProperty("surefire.test.class.path", System.getProperty("java.class.path"));
		Process process = new ProcessBuilder(javaExecutable, "-cp", classpath, LockProbe.class.getName(),
				basePath.getAbsolutePath()).redirectErrorStream(true).start();
		try {
			assertTrue(process.waitFor(20, TimeUnit.SECONDS), "Child process did not finish its lock probe");
			int exit = process.exitValue();
			String output = new String(process.getInputStream().readAllBytes(), java.nio.charset.StandardCharsets.UTF_8);
			assertTrue(exit == 0 || exit == 23, output);
			return exit;
		} finally {
			if (process.isAlive()) {
				process.destroyForcibly();
				process.waitFor();
			}
		}
	}

	public static class LockProbe {
		public static void main(String[] args) {
			PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
			try {
				handler.initialize(perElementParameters(new File(args[0]), false, false));
			} catch (PrivilegeException e) {
				System.exit(23);
			} finally {
				handler.close();
			}
		}
	}

	@Test
	public void shouldExcludeMonolithicAndPerElementWritersInEitherOrder() {
		String target = "PerElementMixedWriterLockTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		Map<String, String> xmlParams = Map.of(PARAM_BASE_PATH, basePath.getAbsolutePath());
		Map<String, String> perElementParams = perElementParameters(basePath, false, false);
		XmlPersistenceHandler xml = new XmlPersistenceHandler();
		PerElementXmlPersistenceHandler competingPerElement = new PerElementXmlPersistenceHandler();
		PerElementXmlPersistenceHandler perElement = new PerElementXmlPersistenceHandler();
		try {
			xml.initialize(xmlParams);
			assertThrows(PrivilegeException.class, () -> competingPerElement.initialize(perElementParams));
			xml.close();
			perElement.initialize(perElementParams);
			XmlPersistenceHandler competing = new XmlPersistenceHandler();
			try {
				assertThrows(PrivilegeException.class, () -> competing.initialize(xmlParams));
			} finally {
				competing.close();
			}
		} finally {
			xml.close();
			competingPerElement.close();
			perElement.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldMigrateExistingExternalIdentityAndPersistedSession() throws Exception {
		String target = "PerElementOidcMigrationTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		XmlPersistenceHandler monolithic = new XmlPersistenceHandler();
		PerElementXmlPersistenceHandler perElement = new PerElementXmlPersistenceHandler();
		try {
			monolithic.initialize(Map.of(PARAM_BASE_PATH, basePath.getAbsolutePath(),
					PARAM_EXTERNAL_IDENTITIES_ENABLED, "true", PARAM_PERSIST_SESSIONS, "true"));
			ExternalIdentity identity = new ExternalIdentity("https://issuer.example/tenant", "subject-123", false, null);
			User user = monolithic.createOrResolveExternalIdentity(externalUser("external-migrate", identity));
			user = monolithic.applyExternalIdentityRoles(user.getUserId(), Set.of("AppUser"));
			user = monolithic.updateExternalIdentity(user.getUserId(),
					user.getExternalIdentity().withRoleOverride(Set.of("AppUser")));
			Certificate certificate = new Certificate(Usage.ANY, "migrated-oidc-session", user.getUserId(),
					user.getUsername(), user.getFirstname(), user.getLastname(), UserState.REMOTE,
					new PasswordCrypt(new byte[]{1, 2}, new byte[]{3, 4}, "PBKDF2WithHmacSHA512", 10000, 256),
					"test-token", "127.0.0.1", ZonedDateTime.now(), false,
					Locale.ENGLISH, Set.of(), user.getRoles(), Map.of(), user.getAuthorizationVersion());
			monolithic.addSession(certificate);
			monolithic.persist();
			assertEquals(1, new li.strolch.privilege.xml.CertificateStubsSaxReader(
					new File(basePath, "PrivilegeSessions.xml")).read().size());
			byte[] usersBefore = Files.readAllBytes(new File(basePath, "PrivilegeUsers.xml").toPath());
			monolithic.close();

			perElement.initialize(perElementParameters(basePath, true, true));
			User migrated = perElement.getUserById(user.getUserId());
			assertNotNull(migrated);
			assertEquals(user.getExternalIdentity(), migrated.getExternalIdentity());
			assertEquals(user.getAuthorizationVersion(), migrated.getAuthorizationVersion());
			assertEquals(Set.of("AppUser"), migrated.getRoles());
			assertEquals("migrated-oidc-session", perElement.getAllSessions().getFirst().getSessionId());
			File[] backups = new File(basePath, "monolithic-backups").listFiles(File::isDirectory);
			assertNotNull(backups);
			assertEquals(1, backups.length);
			assertArrayEquals(usersBefore, Files.readAllBytes(new File(backups[0], "PrivilegeUsers.xml").toPath()));
		} finally {
			monolithic.close();
			perElement.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldRejectCollidingSanitizedUserIdsWithoutOverwriting() {
		PerElementXmlPersistenceHandler handler = (PerElementXmlPersistenceHandler) this.privilegeHandler.getPersistenceHandler();
		User first = localUser("filename/a", "filename-first");
		User second = localUser("filename?a", "filename-second");
		handler.addUser(first);
		try {
			assertThrows(IllegalStateException.class, () -> handler.addUser(second));
			handler.reload();
			assertNotNull(handler.getUser("filename-first"));
			assertNull(handler.getUser("filename-second"));
		} finally {
			handler.removeUserById(first.getUserId());
		}
	}

	@Test
	public void shouldNotCompleteMigrationWithCollidingSanitizedUserIds() throws Exception {
		String target = "PerElementMigrationFilenameCollisionTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		File users = new File(basePath, "PrivilegeUsers.xml");
		new PrivilegeUsersSaxWriter(List.of(localUser("filename/a", "filename-first"),
				localUser("filename?a", "filename-second")), users).write();
		byte[] original = Files.readAllBytes(users.toPath());
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		try {
			assertThrows(PrivilegeException.class,
					() -> handler.initialize(perElementParameters(basePath, true, true)));
			assertArrayEquals(original, Files.readAllBytes(users.toPath()));
		} finally {
			handler.close();
			removeConfigs(target);
		}
	}

	private static User localUser(String id, String username) {
		return new User(id, username, new PasswordCrypt(new byte[]{1, 2}, new byte[]{3, 4},
				"PBKDF2WithHmacSHA512", 10000, 256), "Local", "User", UserState.ENABLED, Set.of(),
				Set.of("AppUser"), Locale.ENGLISH, Map.of(), false, UserHistory.EMPTY);
	}

	@Test
	public void shouldFailClosedAfterExternalAuthorizationStorageFailure() throws Exception {
		String target = "PerElementExternalStorageFailureTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		try {
			handler.initialize(perElementParameters(basePath, true, true));
			User user = handler.createOrResolveExternalIdentity(externalUser("storage-failure",
					new ExternalIdentity("https://issuer.example", "storage-failure", false, null)));
			user = handler.applyExternalIdentityRoles(user.getUserId(), Set.of("AppUser"));
			Path userFile = new File(basePath, "model/users/" + user.getUserId() + ".xml").toPath();
			Files.move(userFile, userFile.resolveSibling("saved-user.xml"));
			Files.createDirectory(userFile);
			User existing = user;
			assertThrows(PrivilegeException.class, () -> handler.updateExternalIdentity(existing.getUserId(),
					existing.getExternalIdentity().withBlocked(true)));
			assertThrows(IllegalStateException.class, () -> handler.getUserById(existing.getUserId()),
					"After an uncertain write, existing sessions must not validate against stale in-memory roles");
		} finally {
			handler.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldPersistExternalIdentityAndAccessControlsAcrossRestart() throws Exception {
		String target = "PerElementExternalIdentityTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		Map<String, String> params = perElementParameters(basePath, true, true);
		ExternalIdentity identity = new ExternalIdentity("https://issuer.example", "subject-1", false, null);
		User candidate = externalUser("oidc-subject-1", identity);
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		User created;
		try {
			handler.initialize(params);
			created = handler.createOrResolveExternalIdentity(candidate);
			assertNotNull(created.getUserId());
			assertSame(created, handler.createOrResolveExternalIdentity(candidate));
			assertSame(created, handler.createOrResolveExternalIdentity(externalUser("renamed-provider-name",
					new ExternalIdentity(identity.issuer(), identity.subject(), false, null))));
			assertThrows(IllegalStateException.class, () -> handler.createOrResolveExternalIdentity(externalUser(
					created.getUsername(), new ExternalIdentity(identity.issuer(), "different-subject", false, null))));
			User localAdmin = handler.getUser("admin");
			assertThrows(IllegalStateException.class, () -> handler.createOrResolveExternalIdentity(externalUser("admin",
					new ExternalIdentity(identity.issuer(), "admin-collision", false, null))));
			assertSame(localAdmin, handler.getUser("admin"), "An external identity must not replace the local admin");

			User mapped = handler.applyExternalIdentityRoles(created.getUserId(), Set.of("AppUser"));
			assertEquals(Set.of("AppUser"), mapped.getRoles());
			assertEquals(1, mapped.getAuthorizationVersion());

			User overridden = handler.updateExternalIdentity(created.getUserId(),
					mapped.getExternalIdentity().withRoleOverride(Set.of()));
			assertTrue(overridden.getRoles().isEmpty(), "An empty override must deny all mapped roles");
			User unoverridden = handler.updateExternalIdentity(created.getUserId(),
					overridden.getExternalIdentity().clearRoleOverride());
			assertEquals(Set.of("AppUser"), unoverridden.getRoles(), "Clearing the override restores mapped roles");
			assertFalse(handler.updateUserState(mapped),
					"A stale login must not restore an older authorization version after an override is cleared");
			assertEquals(unoverridden.getAuthorizationVersion(),
					handler.getUserById(created.getUserId()).getAuthorizationVersion());
			User blocked = handler.updateExternalIdentity(created.getUserId(),
					unoverridden.getExternalIdentity().withBlocked(true));
			assertTrue(blocked.getRoles().isEmpty());
		} finally {
			handler.close();
		}

		PerElementXmlPersistenceHandler restarted = new PerElementXmlPersistenceHandler();
		try {
			restarted.initialize(params);
			User loaded = restarted.getUserById(created.getUserId());
			assertNotNull(loaded);
			assertEquals(identity.issuer(), loaded.getExternalIdentity().issuer());
			assertEquals(identity.subject(), loaded.getExternalIdentity().subject());
			assertTrue(loaded.getExternalIdentity().blocked());
			assertEquals(Set.of("AppUser"), loaded.getExternalIdentity().mappedRoles());
			assertTrue(loaded.getRoles().isEmpty());
		} finally {
			restarted.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldPersistLocalIdentityBindingsAndRevocationReservations() throws Exception {
		String target = "PerElementLocalIdentityBindingsTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		Map<String, String> params = perElementParameters(basePath, true, true);
		ExternalIdentityBinding first = new ExternalIdentityBinding("https://idp.example", "Subject");
		ExternalIdentityBinding caseVariant = new ExternalIdentityBinding("https://idp.example", "subject");
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		String localUserId;
		try {
			handler.initialize(params);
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
					externalUser("linked-remote", new ExternalIdentity(first.issuer(), first.subject(), false, null))));

			handler.unlinkLocalIdentity(localUserId, first);
			assertNull(handler.getUserByIdentityBinding(first));
			assertEquals(localUserId, handler.getIdentityReservation(first).ownerUserId());
		} finally {
			handler.close();
		}

		PerElementXmlPersistenceHandler restarted = new PerElementXmlPersistenceHandler();
		try {
			restarted.initialize(params);
			User local = restarted.getUserById(localUserId);
			assertEquals(Set.of(caseVariant), local.getLocalIdentityBindings());
			assertEquals(localUserId, restarted.getIdentityReservation(first).ownerUserId());
			assertThrows(IllegalStateException.class, () -> restarted.createOrResolveExternalIdentity(
					externalUser("reserved-remote", new ExternalIdentity(first.issuer(), first.subject(), false, null))));

			restarted.linkLocalIdentity(localUserId, first);
			restarted.unlinkLocalIdentity(localUserId, first);
			restarted.releaseIdentityReservation(first, localUserId);
			assertNull(restarted.getIdentityReservation(first));

			User remote = restarted.createOrResolveExternalIdentity(
					externalUser("released-remote", new ExternalIdentity(first.issuer(), first.subject(), false, null)));
			restarted.removeUserById(remote.getUserId());
		} finally {
			restarted.close();
		}

		PerElementXmlPersistenceHandler afterDelete = new PerElementXmlPersistenceHandler();
		try {
			afterDelete.initialize(params);
			assertNull(afterDelete.getUserByIdentityBinding(first));
			assertNotNull(afterDelete.getIdentityReservation(first),
					"Deleting a user must not implicitly release its identity reservation");
			assertThrows(IllegalStateException.class, () -> afterDelete.createOrResolveExternalIdentity(
					externalUser("deleted-owner-remote", new ExternalIdentity(first.issuer(), first.subject(), false, null))));
		} finally {
			afterDelete.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldFailClosedWhenLocalIdentityReservationWriteFails() throws Exception {
		String target = "PerElementLocalIdentityStorageFailureTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		try {
			handler.initialize(perElementParameters(basePath, true, true));
			Path reservations = basePath.toPath().resolve("model/identity-reservations.xml");
			Files.createDirectory(reservations);
			User local = handler.getUser("admin");
			assertThrows(PrivilegeException.class,
					() -> handler.linkLocalIdentity(local.getUserId(), new ExternalIdentityBinding(
							"https://idp.example", "storage-failure")));
			assertThrows(IllegalStateException.class, () -> handler.getUserById(local.getUserId()),
					"A failed durable reservation write must fail the store closed");
		} finally {
			handler.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldSerializeConcurrentLocalIdentityClaims() throws Exception {
		String target = "PerElementConcurrentLocalIdentityClaimsTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		ExecutorService executor = Executors.newFixedThreadPool(2);
		CountDownLatch ready = new CountDownLatch(2);
		CountDownLatch start = new CountDownLatch(1);
		try {
			handler.initialize(perElementParameters(new File("target/" + target), true, true));
			User secondOwner = localUser("binding-owner-2", "binding-owner-2");
			handler.addUser(secondOwner);
			String firstOwnerId = handler.getUser("admin").getUserId();
			ExternalIdentityBinding binding = new ExternalIdentityBinding("https://idp.example", "concurrent-subject");
			Future<Boolean> first = executor.submit(() -> {
				ready.countDown();
				start.await();
				try {
					handler.linkLocalIdentity(firstOwnerId, binding);
					return true;
				} catch (IllegalStateException expected) {
					return false;
				}
			});
			Future<Boolean> second = executor.submit(() -> {
				ready.countDown();
				start.await();
				try {
					handler.linkLocalIdentity(secondOwner.getUserId(), binding);
					return true;
				} catch (IllegalStateException expected) {
					return false;
				}
			});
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
			assertTrue(executor.awaitTermination(10, TimeUnit.SECONDS), "Local identity claimants must terminate");
			handler.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldRejectDuplicateLocalIdentityBindingsOnLoad() throws Exception {
		String target = "PerElementDuplicateLocalIdentityBindingTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		Map<String, String> params = perElementParameters(basePath, true, true);
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		String userId;
		try {
			handler.initialize(params);
			User local = handler.getUser("admin");
			userId = local.getUserId();
			handler.linkLocalIdentity(userId, new ExternalIdentityBinding("https://idp.example", "duplicate"));
		} finally {
			handler.close();
		}

		Path userFile = basePath.toPath().resolve("model/users/" + FileHelper.toSafeFilename(userId) + ".xml");
		String xml = Files.readString(userFile);
		int entryStart = xml.indexOf("<" + LOCAL_IDENTITY_BINDING);
		assertTrue(entryStart >= 0, "A local binding must be serialized");
		int entryEnd = xml.indexOf("/>", entryStart) + 2;
		assertTrue(entryEnd > entryStart, "The local binding must be an empty XML element");
		String entry = xml.substring(entryStart, entryEnd);
		Files.writeString(userFile, xml.substring(0, entryStart) + entry + entry + xml.substring(entryEnd));

		PerElementXmlPersistenceHandler invalid = new PerElementXmlPersistenceHandler();
		try {
			assertThrows(RuntimeException.class, () -> invalid.initialize(params));
		} finally {
			invalid.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldMigrateLegacyRemoteIdentityIntoReservationRegistry() throws Exception {
		String target = "PerElementLegacyRemoteReservationTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		Map<String, String> params = perElementParameters(basePath, true, true);
		ExternalIdentityBinding binding = new ExternalIdentityBinding("https://idp.example", "legacy-remote");
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		String remoteUserId;
		try {
			handler.initialize(params);
			User remote = handler.createOrResolveExternalIdentity(
					externalUser("legacy-remote", new ExternalIdentity(binding.issuer(), binding.subject(), false, null)));
			remoteUserId = remote.getUserId();
		} finally {
			handler.close();
		}
		Files.delete(basePath.toPath().resolve("model/identity-reservations.xml"));

		PerElementXmlPersistenceHandler migrated = new PerElementXmlPersistenceHandler();
		try {
			migrated.initialize(params);
			assertEquals(remoteUserId, migrated.getIdentityReservation(binding).ownerUserId());
			assertEquals(remoteUserId, migrated.getUserByIdentityBinding(binding).getUserId());
		} finally {
			migrated.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldValidateUnchangedExternalIdentityRoles() throws Exception {
		String target = "PerElementExternalIdentityRoleValidationTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		try {
			handler.initialize(perElementParameters(basePath, true, true));
			ExternalIdentity identity = new ExternalIdentity("https://issuer.example", "removed-role", false, null);
			User registered = handler.createOrResolveExternalIdentity(externalUser("oidc-removed-role", identity));
			User mapped = handler.applyExternalIdentityRoles(registered.getUserId(), Set.of("AppUser"));
			handler.removeRole("AppUser");

			assertThrows(IllegalArgumentException.class,
					() -> handler.applyExternalIdentityRoles(mapped.getUserId(), Set.of("AppUser")));
		} finally {
			handler.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldValidateExternalIdentityUserUpdates() throws Exception {
		String target = "PerElementExternalIdentityUserUpdateValidationTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		try {
			handler.initialize(perElementParameters(new File("target/" + target), true, true));
			ExternalIdentity identity = new ExternalIdentity("https://issuer.example", "user-update-validation", false,
					null);
			User pending = handler.createOrResolveExternalIdentity(externalUser("user-update-validation", identity));
			User mapped = handler.applyExternalIdentityRoles(pending.getUserId(), Set.of("AppUser"));

			ZonedDateTime replacedAt = ZonedDateTime.now().truncatedTo(ChronoUnit.MILLIS);
			handler.replaceUser(mapped.withHistory(mapped.getHistory().withLogin(replacedAt)));
			assertEquals(replacedAt, handler.getUserById(mapped.getUserId()).getHistory().getLastLogin());

			ZonedDateTime updatedAt = replacedAt.plusSeconds(1);
			User current = handler.getUserById(mapped.getUserId());
			assertTrue(handler.updateUserState(current.withHistory(current.getHistory().withLogin(updatedAt))));
			assertEquals(updatedAt, handler.getUserById(mapped.getUserId()).getHistory().getLastLogin());

			ExternalIdentity changedControls = current.getExternalIdentity().withBlocked(true);
			User mismatchedControls = current.withExternalIdentity(changedControls);
			assertEquals("External identity controls must use the dedicated update operation",
					assertThrows(UnsupportedOperationException.class, () -> handler.replaceUser(mismatchedControls))
							.getMessage());
			assertEquals("External identity controls must use the dedicated update operation",
					assertThrows(UnsupportedOperationException.class,
							() -> handler.updateUserState(mismatchedControls)).getMessage());

			User mismatchedRoles = current.withRoles(Set.of());
			assertEquals("External identity access must use the dedicated mapping operations",
					assertThrows(IllegalArgumentException.class, () -> handler.replaceUser(mismatchedRoles)).getMessage());
			assertEquals("External identity access must use the dedicated mapping operations",
					assertThrows(IllegalArgumentException.class, () -> handler.updateUserState(mismatchedRoles))
							.getMessage());

			User withLocalGroups = new User(current.getUserId(), current.getUsername(), current.getPasswordCrypt(),
					current.getFirstname(), current.getLastname(), current.getUserState(), Set.of("GroupA"),
					current.getRoles(), current.getLocale(), current.getProperties(), current.isPasswordChangeRequested(),
					current.getHistory(), current.getExternalIdentity(), current.getAuthorizationVersion());
			assertThrows(IllegalArgumentException.class, () -> handler.replaceUser(withLocalGroups));
			assertThrows(IllegalArgumentException.class, () -> handler.updateUserState(withLocalGroups));

			User staleVersionWithChangedControls = current.withAuthorizationVersion(current.getAuthorizationVersion() - 1)
					.withExternalIdentity(changedControls);
			assertFalse(handler.updateUserState(staleVersionWithChangedControls),
					"Stale external identity versions must return before validating changed controls");
		} finally {
			handler.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldRejectPrePopulatedMappedRolesOnExternalIdentityRegistration() throws Exception {
		String target = "PerElementExternalIdentityPreMappedRolesTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		try {
			handler.initialize(perElementParameters(basePath, true, true));
			ExternalIdentity identity = new ExternalIdentity("https://issuer.example", "pre-mapped-roles", false, null)
					.withMappedRoles(Set.of("AppUser"));
			assertThrows(IllegalArgumentException.class,
					() -> handler.createOrResolveExternalIdentity(externalUser("oidc-pre-mapped", identity)));
			assertTrue(handler.getAllUsers()
					.stream()
					.noneMatch(user -> identity.hasSameBinding(user.getExternalIdentity())));
		} finally {
			handler.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldNotRestoreExternalIdentitySessionAfterDurableRevocation() throws Exception {
		String target = "PerElementExternalIdentitySessionTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		Map<String, String> params = perElementParameters(basePath, true, true);
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		String userId;
		File sessionFile = new File(basePath, "state/sessions/session-oidc-revoked.properties");
		try {
			handler.initialize(params);
			User created = handler.createOrResolveExternalIdentity(externalUser("oidc-session-user",
					new ExternalIdentity("https://issuer.example", "session-subject", false, null)));
			User mapped = handler.applyExternalIdentityRoles(created.getUserId(), Set.of("AppUser"));
			userId = mapped.getUserId();
			Certificate certificate = new Certificate(Usage.ANY, "session-oidc-revoked", userId, mapped.getUsername(),
					mapped.getFirstname(), mapped.getLastname(), UserState.REMOTE,
					PasswordCrypt.of(new byte[0], new byte[0]), "test-token", "127.0.0.1", ZonedDateTime.now(), false,
					Locale.ENGLISH, Set.of(), mapped.getRoles(), Map.of(), mapped.getAuthorizationVersion());
			handler.addSession(certificate);
			assertTrue(sessionFile.isFile(), "OIDC session must be persisted");

			User blocked = handler.updateExternalIdentity(userId, mapped.getExternalIdentity().withBlocked(true));
			assertTrue(blocked.getRoles().isEmpty());
			handler.removeSession(certificate.getSessionId());
			assertFalse(sessionFile.exists(), "Revoked session file must be removed immediately");
		} finally {
			handler.close();
		}

		PerElementXmlPersistenceHandler restarted = new PerElementXmlPersistenceHandler();
		try {
			restarted.initialize(params);
			assertTrue(restarted.getAllSessions().isEmpty(), "Revoked session must not be restored after restart");
			assertTrue(restarted.getUserById(userId).getRoles().isEmpty());
		} finally {
			restarted.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldSerializeLocalAndExternalUsernameClaimsCaseInsensitively() throws Exception {
		String target = "PerElementIdentityRaceTest";
		removeConfigs(target);
		prepareConfigs(target, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		File basePath = new File("target/" + target);
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		handler.initialize(perElementParameters(basePath, false, true));

		CountDownLatch start = new CountDownLatch(1);
		ExecutorService executor = Executors.newFixedThreadPool(2);
		try {
			Future<Boolean> local = executor.submit(() -> {
				start.await();
				try {
					handler.addUser(new User("local-race", "race-user", new PasswordCrypt("pwd".getBytes(),
							"salt".getBytes(), "PBKDF2WithHmacSHA512", 10000, 256), "Local", "User",
							UserState.ENABLED, Set.of(), Set.of("AppUser"), Locale.ENGLISH, Map.of(), false,
							UserHistory.EMPTY));
					return true;
				} catch (IllegalStateException e) {
					return false;
				}
			});
			Future<Boolean> external = executor.submit(() -> {
				start.await();
				try {
					handler.createOrResolveExternalIdentity(externalUser("RACE-USER",
							new ExternalIdentity("https://issuer.example", "race-subject", false, null)));
					return true;
				} catch (IllegalStateException e) {
					return false;
				}
			});
			start.countDown();
			assertNotEquals(local.get(10, TimeUnit.SECONDS), external.get(10, TimeUnit.SECONDS),
					"Exactly one local or external identity creation may claim the normalized username");
			assertEquals(1, handler.getAllUsers()
					.stream()
					.filter(user -> user.getUsername().equalsIgnoreCase("race-user"))
					.count());
		} finally {
			executor.shutdownNow();
			handler.close();
			removeConfigs(target);
		}
	}

	private static Map<String, String> perElementParameters(File basePath, boolean autoMigrate,
			boolean externalIdentitiesEnabled) {
		return Map.of(PARAM_BASE_PATH, basePath.getAbsolutePath(), PARAM_MODEL_DIR, "model", PARAM_STATE_DIR, "state",
				PARAM_AUTO_MIGRATE_MONOLITHIC, String.valueOf(autoMigrate), PARAM_EXTERNAL_IDENTITIES_ENABLED,
						String.valueOf(externalIdentitiesEnabled), PARAM_PERSIST_SESSIONS, "true");
	}

	private static User externalUser(String username, ExternalIdentity identity) {
		return new User(null, username, null, "OIDC", "User", UserState.REMOTE, Set.of(), Set.of(), Locale.ENGLISH,
				Map.of(), false, UserHistory.EMPTY, identity, 0);
	}

	@Test
	public void shouldAuthenticateAndHydrateState() {
		Certificate cert = privilegeHandler.authenticate("admin", "admin".toCharArray(), false);
		assertNotNull(cert);
		PrivilegeContext ctx = privilegeHandler.validate(cert);
		assertNotNull(ctx);
		assertEquals("admin", ctx.getUsername());
		privilegeHandler.invalidate(cert);
	}

	@Test
	public void shouldIsolateRuntimeStateFromStaticModel() throws IOException {
		PerElementXmlPersistenceHandler handler = (PerElementXmlPersistenceHandler) this.privilegeHandler.getPersistenceHandler();

		User admin = handler.getUser("admin");
		assertNotNull(admin);

		File adminXml = new File(BASE_PATH + "/model/users", admin.getUserId() + ".xml");
		File adminState = new File(BASE_PATH + "/state/users", admin.getUserId() + ".properties");

		assertTrue(adminXml.exists());
		byte[] xmlBytesBefore = Files.readAllBytes(adminXml.toPath());
		long xmlModifiedBefore = adminXml.lastModified();

		// Update only user history (login update)
		ZonedDateTime now = ZonedDateTime.now().truncatedTo(ChronoUnit.MILLIS);
		UserHistory updatedHistory = admin.getHistory().withLogin(now);
		User updatedUser = admin.withHistory(updatedHistory);
		handler.replaceUser(updatedUser);

		// Verify XML was NOT changed
		byte[] xmlBytesAfter = Files.readAllBytes(adminXml.toPath());
		long xmlModifiedAfter = adminXml.lastModified();
		assertEquals(new String(xmlBytesBefore), new String(xmlBytesAfter), "XML content must remain untouched when only history changes");
		assertEquals(xmlModifiedBefore, xmlModifiedAfter, "XML last modified must remain untouched");

		// Verify state file was updated
		assertTrue(adminState.exists());
		Properties adminProps = new Properties();
		try (var in = Files.newInputStream(adminState.toPath())) {
			adminProps.load(in);
		}
		assertTrue(adminProps.containsKey(PROP_LAST_LOGIN));
		assertEquals(ISO8601.toString(now), adminProps.getProperty(PROP_LAST_LOGIN));

		// Verify reload hydrates history
		handler.reload();
		User reloadedAdmin = handler.getUser("admin");
		assertNotNull(reloadedAdmin);
		assertEquals(now, reloadedAdmin.getHistory().getLastLogin());
	}

	@Test
	public void shouldUpdateUserStateDirectly() throws IOException {
		PerElementXmlPersistenceHandler handler = (PerElementXmlPersistenceHandler) this.privilegeHandler.getPersistenceHandler();

		User admin = handler.getUser("admin");
		assertNotNull(admin);

		File adminXml = new File(BASE_PATH + "/model/users", admin.getUserId() + ".xml");
		File adminState = new File(BASE_PATH + "/state/users", admin.getUserId() + ".properties");

		assertTrue(adminXml.exists());
		byte[] xmlBytesBefore = Files.readAllBytes(adminXml.toPath());
		long xmlModifiedBefore = adminXml.lastModified();

		// Update user state directly via updateUserState()
		ZonedDateTime now = ZonedDateTime.now().truncatedTo(ChronoUnit.MILLIS);
		UserHistory updatedHistory = admin.getHistory().withLogin(now);
		User updatedUser = admin.withHistory(updatedHistory);
		boolean updated = handler.updateUserState(updatedUser);
		assertTrue(updated);

		// Verify XML was NOT changed
		byte[] xmlBytesAfter = Files.readAllBytes(adminXml.toPath());
		long xmlModifiedAfter = adminXml.lastModified();
		assertEquals(new String(xmlBytesBefore), new String(xmlBytesAfter), "XML content must remain untouched during updateUserState");
		assertEquals(xmlModifiedBefore, xmlModifiedAfter, "XML last modified must remain untouched");

		// Verify state file was updated
		assertTrue(adminState.exists());
		Properties adminProps = new Properties();
		try (var in = Files.newInputStream(adminState.toPath())) {
			adminProps.load(in);
		}
		assertTrue(adminProps.containsKey(PROP_LAST_LOGIN));
		assertEquals(ISO8601.toString(now), adminProps.getProperty(PROP_LAST_LOGIN));

		// Verify reload hydrates history
		handler.reload();
		User reloadedAdmin = handler.getUser("admin");
		assertNotNull(reloadedAdmin);
		assertEquals(now, reloadedAdmin.getHistory().getLastLogin());
	}

	@Test
	public void shouldIsolateTokenRuntimeStateFromStaticModel() throws IOException {
		PerElementXmlPersistenceHandler handler = (PerElementXmlPersistenceHandler) this.privilegeHandler.getPersistenceHandler();

		String tokenId = UUID.randomUUID().toString();
		ZonedDateTime now = ZonedDateTime.now().truncatedTo(ChronoUnit.MILLIS);
		PersonalAccessToken token = new PersonalAccessToken(tokenId, "admin", "Test Isolation Token",
				new PasswordCrypt("pwd".getBytes(), "salt".getBytes(), "PBKDF2WithHmacSHA512", 10000, 256), now,
				now.plusDays(10), null, Map.of());
		handler.addAccessToken(token);

		File tokenXml = new File(BASE_PATH + "/model/tokens", tokenId + ".xml");
		File tokenState = new File(BASE_PATH + "/state/tokens", tokenId + ".properties");

		assertTrue(tokenXml.exists());
		byte[] xmlBytesBefore = Files.readAllBytes(tokenXml.toPath());
		long xmlModifiedBefore = tokenXml.lastModified();

		// Update token last used
		ZonedDateTime lastUsed = now.plusHours(1);
		boolean updated = handler.updateAccessTokenLastUsed(tokenId, lastUsed);
		assertTrue(updated);

		// Verify XML was NOT modified
		byte[] xmlBytesAfter = Files.readAllBytes(tokenXml.toPath());
		long xmlModifiedAfter = tokenXml.lastModified();
		assertEquals(new String(xmlBytesBefore), new String(xmlBytesAfter), "Token XML content must remain untouched when lastUsed changes");
		assertEquals(xmlModifiedBefore, xmlModifiedAfter, "Token XML last modified must remain untouched");

		// Verify state file was created and contains lastUsed
		assertTrue(tokenState.exists());
		Properties tokenProps = new Properties();
		try (var in = Files.newInputStream(tokenState.toPath())) {
			tokenProps.load(in);
		}
		assertTrue(tokenProps.containsKey(PROP_LAST_USED));
		assertEquals(ISO8601.toString(lastUsed), tokenProps.getProperty(PROP_LAST_USED));

		// Clean up
		handler.removeAccessToken(tokenId);
		assertFalse(tokenXml.exists());
		assertFalse(tokenState.exists());
	}

	@Test
	public void shouldPerformModelCrudOperations() throws IOException {
		PerElementXmlPersistenceHandler handler = (PerElementXmlPersistenceHandler) this.privilegeHandler.getPersistenceHandler();

		// 1. Role CRUD
		Role newRole = new Role("CustomRole",
				Map.of("priv1", new Privilege("priv1", "DefaultPrivilege", true, Set.of(), Set.of())));
		handler.addRole(newRole);
		File roleFile = new File(BASE_PATH + "/model/roles", "CustomRole.xml");
		assertTrue(roleFile.exists());
		assertEquals(newRole, handler.getRole("CustomRole"));

		Role updatedRole = new Role("CustomRole",
				Map.of("priv2", new Privilege("priv2", "DefaultPrivilege", true, Set.of(), Set.of())));
		handler.replaceRole(updatedRole);
		assertEquals(updatedRole, handler.getRole("CustomRole"));

		Role removedRole = handler.removeRole("CustomRole");
		assertEquals(updatedRole, removedRole);
		assertFalse(roleFile.exists());
		assertNull(handler.getRole("CustomRole"));

		// 2. Group CRUD
		Group newGroup = new Group("CustomGroup", Set.of("AppUser"), Map.of("prop1", "val1"));
		handler.addGroup(newGroup);
		File groupFile = new File(BASE_PATH + "/model/groups", "CustomGroup.xml");
		assertTrue(groupFile.exists());
		assertEquals(newGroup, handler.getGroup("CustomGroup"));

		Group updatedGroup = new Group("CustomGroup", Set.of("AppUser", "PrivilegeAdmin"), Map.of("prop1", "val2"));
		handler.replaceGroup(updatedGroup);
		assertEquals(updatedGroup, handler.getGroup("CustomGroup"));

		Group removedGroup = handler.removeGroup("CustomGroup");
		assertEquals(updatedGroup, removedGroup);
		assertFalse(groupFile.exists());
		assertNull(handler.getGroup("CustomGroup"));

		// 3. User CRUD
		String newUserId = UUID.randomUUID().toString();
		User newUser = new User(newUserId, "testuser",
				new PasswordCrypt("pwd".getBytes(), "salt".getBytes(), "PBKDF2WithHmacSHA512", 10000, 256), "Test",
				"User", UserState.ENABLED, Set.of(), Set.of("AppUser"), Locale.ENGLISH, Map.of(), false,
				UserHistory.EMPTY);
		handler.addUser(newUser);

		File userXml = new File(BASE_PATH + "/model/users", newUserId + ".xml");
		assertTrue(userXml.exists());
		assertEquals(newUser, handler.getUser("testuser"));
		assertEquals(newUser, handler.getUserById(newUserId));

		// Replace static config
		User updatedUser = new User(newUserId, "testuser", newUser.getPasswordCrypt(), "Updated", "Name",
				UserState.ENABLED, Set.of(), Set.of("AppUser"), Locale.ENGLISH, Map.of("key", "val"), false,
				UserHistory.EMPTY);
		handler.replaceUser(updatedUser);
		assertEquals("Updated", handler.getUser("testuser").getFirstname());

		User removedUser = handler.removeUserById(newUserId);
		assertEquals(updatedUser, removedUser);
		assertFalse(userXml.exists());
		assertNull(handler.getUser("testuser"));
		assertNull(handler.getUserById(newUserId));
	}

	@Test
	public void shouldHandleConcurrentLoginsWithoutContention() throws Exception {
		PerElementXmlPersistenceHandler handler = (PerElementXmlPersistenceHandler) this.privilegeHandler.getPersistenceHandler();

		// Create 10 distinct users
		List<User> createdUsers = new ArrayList<>();
		for (int i = 0; i < 10; i++) {
			String userId = "concurrent_user_" + i;
			String username = "user_" + i;
			User user = new User(userId, username,
					new PasswordCrypt("pwd".getBytes(), "salt".getBytes(), "PBKDF2WithHmacSHA512", 10000, 256), "First",
					"Last", UserState.ENABLED, Set.of(), Set.of("AppUser"), Locale.ENGLISH, Map.of(), false,
					UserHistory.EMPTY);
			handler.addUser(user);
			createdUsers.add(user);
		}

		int threadCount = 10;
		int iterationsPerThread = 50;
		ExecutorService executor = Executors.newFixedThreadPool(threadCount);
		CountDownLatch startLatch = new CountDownLatch(1);
		List<Future<Void>> futures = new ArrayList<>();

		for (int t = 0; t < threadCount; t++) {
			final int userIndex = t;
			Callable<Void> task = () -> {
				startLatch.await();
				User user = createdUsers.get(userIndex);
				for (int iter = 0; iter < iterationsPerThread; iter++) {
					ZonedDateTime loginTime = ZonedDateTime.now().truncatedTo(ChronoUnit.MILLIS);
					User current = handler.getUserById(user.getUserId());
					handler.replaceUser(current.withHistory(current.getHistory().withLogin(loginTime)));
				}
				return null;
			};
			futures.add(executor.submit(task));
		}

		startLatch.countDown();
		for (Future<Void> future : futures) {
			future.get(30, TimeUnit.SECONDS);
		}
		executor.shutdown();

		// Verify state for all users
		for (User user : createdUsers) {
			User reloaded = handler.getUserById(user.getUserId());
			assertNotNull(reloaded);
			assertFalse(reloaded.isHistoryEmpty());
			assertFalse(reloaded.getHistory().isLastLoginEmpty());

			File stateFile = new File(BASE_PATH + "/state/users", user.getUserId() + ".properties");
			assertTrue(stateFile.exists());

			// Clean up
			handler.removeUserById(user.getUserId());
			assertFalse(stateFile.exists());
		}
	}

	@Test
	public void shouldHandleConcurrentTokenUsageUpdates() throws Exception {
		PerElementXmlPersistenceHandler handler = (PerElementXmlPersistenceHandler) this.privilegeHandler.getPersistenceHandler();

		// Create 10 distinct tokens
		List<PersonalAccessToken> createdTokens = new ArrayList<>();
		ZonedDateTime now = ZonedDateTime.now().truncatedTo(ChronoUnit.MILLIS);
		for (int i = 0; i < 10; i++) {
			String tokenId = "concurrent_token_" + i;
			PersonalAccessToken token = new PersonalAccessToken(tokenId, "admin", "Token " + i,
					new PasswordCrypt("pwd".getBytes(), "salt".getBytes(), "PBKDF2WithHmacSHA512", 10000, 256), now,
					now.plusDays(10), null, Map.of());
			handler.addAccessToken(token);
			createdTokens.add(token);
		}

		int threadCount = 10;
		int iterationsPerThread = 50;
		ExecutorService executor = Executors.newFixedThreadPool(threadCount);
		CountDownLatch startLatch = new CountDownLatch(1);
		List<Future<Void>> futures = new ArrayList<>();

		for (int t = 0; t < threadCount; t++) {
			final int tokenIndex = t;
			Callable<Void> task = () -> {
				startLatch.await();
				String tokenId = createdTokens.get(tokenIndex).tokenId();
				for (int iter = 0; iter < iterationsPerThread; iter++) {
					ZonedDateTime usageTime = ZonedDateTime.now().truncatedTo(ChronoUnit.MILLIS);
					boolean updated = handler.updateAccessTokenLastUsed(tokenId, usageTime);
					assertTrue(updated);
				}
				return null;
			};
			futures.add(executor.submit(task));
		}

		startLatch.countDown();
		for (Future<Void> future : futures) {
			future.get(30, TimeUnit.SECONDS);
		}
		executor.shutdown();

		// Verify state for all tokens
		for (PersonalAccessToken token : createdTokens) {
			PersonalAccessToken reloaded = handler.getAccessToken(token.tokenId());
			assertNotNull(reloaded);
			assertNotNull(reloaded.lastUsed());

			File stateFile = new File(BASE_PATH + "/state/tokens", token.tokenId() + ".properties");
			assertTrue(stateFile.exists());

			// Clean up
			handler.removeAccessToken(token.tokenId());
			assertFalse(stateFile.exists());
		}
	}

	@Test
	public void shouldHandleContentionOnSameUser() throws Exception {
		PerElementXmlPersistenceHandler handler = (PerElementXmlPersistenceHandler) this.privilegeHandler.getPersistenceHandler();

		String userId = "contended_user";
		User user = new User(userId, "contended_user",
				new PasswordCrypt("pwd".getBytes(), "salt".getBytes(), "PBKDF2WithHmacSHA512", 10000, 256), "Contended",
				"User", UserState.ENABLED, Set.of(), Set.of("AppUser"), Locale.ENGLISH, Map.of(), false,
				UserHistory.EMPTY);
		handler.addUser(user);

		int threadCount = 8;
		int iterations = 30;
		ExecutorService executor = Executors.newFixedThreadPool(threadCount);
		CountDownLatch startLatch = new CountDownLatch(1);
		List<Future<Void>> futures = new ArrayList<>();

		for (int t = 0; t < threadCount; t++) {
			Callable<Void> task = () -> {
				startLatch.await();
				for (int i = 0; i < iterations; i++) {
					ZonedDateTime now = ZonedDateTime.now().truncatedTo(ChronoUnit.MILLIS);
					User current = handler.getUserById(userId);
					handler.replaceUser(current.withHistory(current.getHistory().withLogin(now)));
				}
				return null;
			};
			futures.add(executor.submit(task));
		}

		startLatch.countDown();
		for (Future<Void> future : futures) {
			future.get(30, TimeUnit.SECONDS);
		}
		executor.shutdown();

		User finalUser = handler.getUserById(userId);
		assertNotNull(finalUser);
		assertFalse(finalUser.isHistoryEmpty());

		handler.removeUserById(userId);
	}

	@Test
	public void shouldValidateDuplicatesAndReferences() {
		PerElementXmlPersistenceHandler handler = (PerElementXmlPersistenceHandler) this.privilegeHandler.getPersistenceHandler();

		// Duplicate username
		User duplicateUsername = new User("unique_id_999", "admin", null, "A", "B", UserState.ENABLED, Set.of(),
				Set.of("AppUser"), Locale.ENGLISH, Map.of(), false, UserHistory.EMPTY);
		assertThrows(IllegalStateException.class, () -> handler.addUser(duplicateUsername));

		// Duplicate userId
		User duplicateUserId = new User("1", "unique_username_999", null, "A", "B", UserState.ENABLED, Set.of(),
				Set.of("AppUser"), Locale.ENGLISH, Map.of(), false, UserHistory.EMPTY);
		assertThrows(IllegalStateException.class, () -> handler.addUser(duplicateUserId));

		// Duplicate role
		Role duplicateRole = new Role("PrivilegeAdmin", Map.of());
		assertThrows(IllegalStateException.class, () -> handler.addRole(duplicateRole));

		// Duplicate group
		Group duplicateGroup = new Group("GroupA", Set.of(), Map.of());
		assertThrows(IllegalStateException.class, () -> handler.addGroup(duplicateGroup));
	}

	@Test
	public void shouldHandleSpecialCharactersInIdentifiers() {
		PerElementXmlPersistenceHandler handler = (PerElementXmlPersistenceHandler) this.privilegeHandler.getPersistenceHandler();

		String specialUserId = "domain\\user@example.com";
		User user = new User(specialUserId, "special_user",
				new PasswordCrypt("pwd".getBytes(), "salt".getBytes(), "PBKDF2WithHmacSHA512", 10000, 256), "Special",
				"User", UserState.ENABLED, Set.of(), Set.of("AppUser"), Locale.ENGLISH, Map.of(), false,
				UserHistory.EMPTY);
		handler.addUser(user);

		String safeFilename = FileHelper.toSafeFilename(specialUserId);
		File userXml = new File(BASE_PATH + "/model/users", safeFilename + ".xml");
		assertTrue(userXml.exists(), "File with sanitized filename should exist: " + userXml.getName());

		User fetched = handler.getUserById(specialUserId);
		assertEquals(user, fetched);

		handler.removeUserById(specialUserId);
		assertFalse(userXml.exists());
	}

	@Test
	public void shouldHandleNonExistentTokenUpdate() {
		PerElementXmlPersistenceHandler handler = (PerElementXmlPersistenceHandler) this.privilegeHandler.getPersistenceHandler();

		boolean updated = handler.updateAccessTokenLastUsed("non-existent-token-id", ZonedDateTime.now());
		assertFalse(updated);
	}

	@Test
	public void shouldRemoveOrphanTokensOnReload() {
		PerElementXmlPersistenceHandler handler = (PerElementXmlPersistenceHandler) this.privilegeHandler.getPersistenceHandler();

		String orphanTokenId = UUID.randomUUID().toString();
		ZonedDateTime now = ZonedDateTime.now().truncatedTo(ChronoUnit.MILLIS);
		PersonalAccessToken orphanToken = new PersonalAccessToken(orphanTokenId, "non_existent_user_999",
				"Orphan Token",
				new PasswordCrypt("pwd".getBytes(), "salt".getBytes(), "PBKDF2WithHmacSHA512", 10000, 256), now,
				now.plusDays(10), null, Map.of());
		handler.addAccessToken(orphanToken);
		assertNotNull(handler.getAccessToken(orphanTokenId));

		// Reload should detect that non_existent_user_999 does not exist and remove orphan token from in-memory map
		handler.reload();
		assertNull(handler.getAccessToken(orphanTokenId), "Orphan token should be removed upon reload");

		// Clean up file
		handler.removeAccessToken(orphanTokenId);
	}

	@Test
	public void shouldSupportConcurrentReadsWhileWriting() throws Exception {
		PerElementXmlPersistenceHandler handler = (PerElementXmlPersistenceHandler) this.privilegeHandler.getPersistenceHandler();

		String writerUserId = "reader_writer_user";
		User user = new User(writerUserId, "rw_user",
				new PasswordCrypt("pwd".getBytes(), "salt".getBytes(), "PBKDF2WithHmacSHA512", 10000, 256), "RW",
				"User", UserState.ENABLED, Set.of(), Set.of("AppUser"), Locale.ENGLISH, Map.of(), false,
				UserHistory.EMPTY);
		handler.addUser(user);

		int readersCount = 4;
		int writersCount = 2;
		int iterations = 100;
		ExecutorService executor = Executors.newFixedThreadPool(readersCount + writersCount);
		CountDownLatch latch = new CountDownLatch(1);
		AtomicInteger readErrors = new AtomicInteger(0);
		List<Future<Void>> futures = new ArrayList<>();

		// Readers
		for (int r = 0; r < readersCount; r++) {
			futures.add(executor.submit(() -> {
				latch.await();
				for (int i = 0; i < iterations; i++) {
					User u = handler.getUser("rw_user");
					if (u == null || !u.getUsername().equals("rw_user")) {
						readErrors.incrementAndGet();
					}
					List<User> all = handler.getAllUsers();
					if (all.isEmpty()) {
						readErrors.incrementAndGet();
					}
				}
				return null;
			}));
		}

		// Writers
		for (int w = 0; w < writersCount; w++) {
			futures.add(executor.submit(() -> {
				latch.await();
				for (int i = 0; i < iterations; i++) {
					ZonedDateTime now = ZonedDateTime.now().truncatedTo(ChronoUnit.MILLIS);
					User curr = handler.getUserById(writerUserId);
					if (curr != null) {
						handler.updateUserState(curr.withHistory(curr.getHistory().withLogin(now)));
					}
				}
				return null;
			}));
		}

		latch.countDown();
		for (Future<Void> future : futures) {
			future.get(30, TimeUnit.SECONDS);
		}
		executor.shutdown();

		assertEquals(0, readErrors.get());
		handler.removeUserById(writerUserId);
	}

	@Test
	public void shouldPersistAndReloadSessionsPerElement() throws Exception {
		File sessionsStateDir = new File(BASE_PATH, "state/sessions");
		assertTrue(sessionsStateDir.exists(), "State sessions dir should exist");

		// Login and assert session properties file is created
		login("admin", "admin".toCharArray());
		Certificate cert = ctx.getCertificate();
		File sessionFile = new File(sessionsStateDir, cert.getSessionId() + ".properties");
		assertTrue(sessionFile.exists(), "Session file should be created: " + sessionFile.getAbsolutePath());

		// Read properties to verify content
		Properties props = new Properties();
		try (InputStream in = Files.newInputStream(sessionFile.toPath())) {
			props.load(in);
		}
		assertEquals(cert.getSessionId(), props.getProperty(PROP_SESSION_ID));
		assertEquals("admin", props.getProperty(PROP_USERNAME));
		assertEquals(Usage.ANY.name(), props.getProperty(PROP_USAGE));
		assertNotNull(props.getProperty(PROP_AUTH_TOKEN));
		assertNotNull(props.getProperty(PROP_LOGIN_TIME));
		assertNotNull(props.getProperty(PROP_LAST_ACCESS));

		// Validate and verify update of lastAccess
		Thread.sleep(50L);
		this.privilegeHandler.validate(cert);
		Properties updatedProps = new Properties();
		try (InputStream in = Files.newInputStream(sessionFile.toPath())) {
			updatedProps.load(in);
		}
		assertNotNull(updatedProps.getProperty(PROP_LAST_ACCESS));

		// Re-initialize and verify session restored
		initialize(TARGET_DST, "PrivilegeConfigPerElement.xml");
		PrivilegeContext restoredCtx = this.privilegeHandler.validate(cert);
		assertNotNull(restoredCtx, "Restored session must be valid");
		assertEquals("admin", restoredCtx.getUsername());

		// Invalidate and verify file deletion
		this.privilegeHandler.invalidate(cert);
		assertFalse(sessionFile.exists(), "Session file should be deleted on invalidation");
	}

	@Test
	public void shouldAutoMigrateSessionsFromMonolithicXml() throws Exception {
		String testTarget = "PerElementSessionMigrationTest";
		String testBasePath = "target/" + testTarget;
		removeConfigs(testTarget);
		prepareConfigs(testTarget, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");

		// Write a monolithic PrivilegeSessions.xml in base path
		File monolithicSessions = new File(testBasePath, "PrivilegeSessions.xml");
		PasswordCrypt crypt = PasswordCrypt.parse("$PBKDF2WithHmacSHA512,10000,256$01020304$05060708");
		List<CertificateStub> stubs = List.of(
				new CertificateStub(Usage.ANY, "migrated-session-123", "admin", crypt, "127.0.0.1",
						Locale.ENGLISH, ZonedDateTime.now().minusHours(1), ZonedDateTime.now().minusMinutes(10), false)
		);
		new CertificateStubsSaxWriter(stubs, monolithicSessions).write();
		assertTrue(monolithicSessions.exists());

		// Initialize handler with auto-migrate
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		handler.initialize(Map.of(PARAM_BASE_PATH, testBasePath, PARAM_MODEL_DIR, "model", PARAM_STATE_DIR,
				"state", PARAM_AUTO_MIGRATE_MONOLITHIC, "true", PARAM_PERSIST_SESSIONS, "true"));

		// Verify sessions migrated to individual state files
		File migratedSessionFile = new File(testBasePath, "state/sessions/migrated-session-123.properties");
		assertTrue(migratedSessionFile.exists(), "Migrated session file should exist at " + migratedSessionFile.getAbsolutePath());

		List<CertificateStub> allSessions = handler.getAllSessions();
		assertEquals(1, allSessions.size());
		CertificateStub migratedStub = allSessions.get(0);
		assertEquals("migrated-session-123", migratedStub.getSessionId());
		assertEquals("admin", migratedStub.getUsername());
		assertEquals(crypt, migratedStub.getAuthTokenCrypt());

		// Clean up
		handler.close();
		removeConfigs(testTarget);
	}

	@Test
	public void shouldHandleCorruptedSessionFileGracefully() throws Exception {
		PerElementXmlPersistenceHandler handler = (PerElementXmlPersistenceHandler) this.privilegeHandler.getPersistenceHandler();

		File corruptedFile = new File(BASE_PATH, "state/sessions/corrupted-session.properties");
		Files.writeString(corruptedFile.toPath(), "invalid session properties without required fields\n");

		List<CertificateStub> sessions = handler.getAllSessions();
		assertNotNull(sessions);
		// Corrupted session was ignored
		assertTrue(sessions.stream().noneMatch(s -> "corrupted-session".equals(s.getSessionId())));

		// Clean up
		if (corruptedFile.exists())
			corruptedFile.delete();
	}

	@Test
	public void shouldNotPersistSessionsWhenPersistSessionsFalse() {
		stopPrivilegeHandler();
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		handler.initialize(Map.of(PARAM_BASE_PATH, BASE_PATH, PARAM_MODEL_DIR, "model", PARAM_STATE_DIR,
				"state", PARAM_AUTO_MIGRATE_MONOLITHIC, "false", PARAM_PERSIST_SESSIONS, "false"));
		try {
			Certificate cert = new Certificate(Usage.ANY, "disabled-session-123", "admin", "admin", "First", "Last",
					UserState.ENABLED, PasswordCrypt.of(new byte[0], new byte[0]), "token-123", "127.0.0.1",
					ZonedDateTime.now(), false, Locale.ENGLISH, Set.of(), Set.of(), Map.of());
			handler.addSession(cert);
			File sessionFile = new File(BASE_PATH, "state/sessions/disabled-session-123.properties");
			assertFalse(sessionFile.exists(), "Session file should NOT be created when persistSessions is false");
			assertTrue(handler.getAllSessions().isEmpty(), "getAllSessions should return empty list when persistSessions is false");
		} finally {
			handler.close();
		}
	}

	@Test
	public void shouldNotAutoMigrateSessionsWhenPersistSessionsFalse() throws Exception {
		String testTarget = "PerElementSessionMigrationDisabledTest";
		removeConfigs(testTarget);
		prepareConfigs(testTarget, "PrivilegeConfigPerElement.xml", "PrivilegeUsers.xml", "PrivilegeGroups.xml",
				"PrivilegeRoles.xml");
		String testBasePath = "target/" + testTarget;

		// Write a monolithic PrivilegeSessions.xml in base path
		File monolithicSessions = new File(testBasePath, "PrivilegeSessions.xml");
		PasswordCrypt crypt = PasswordCrypt.parse("$PBKDF2WithHmacSHA512,10000,256$01020304$05060708");
		List<CertificateStub> stubs = List.of(
				new CertificateStub(Usage.ANY, "migrated-session-disabled", "admin", crypt, "127.0.0.1",
						Locale.ENGLISH, ZonedDateTime.now().minusHours(1), ZonedDateTime.now().minusMinutes(10), false)
		);
		new CertificateStubsSaxWriter(stubs, monolithicSessions).write();
		assertTrue(monolithicSessions.exists());

		// Initialize handler with auto-migrate but persistSessions=false
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		handler.initialize(Map.of(PARAM_BASE_PATH, testBasePath, PARAM_MODEL_DIR, "model", PARAM_STATE_DIR,
				"state", PARAM_AUTO_MIGRATE_MONOLITHIC, "true", PARAM_PERSIST_SESSIONS, "false"));

		// Verify sessions are NOT migrated to individual state files
		File migratedSessionFile = new File(testBasePath, "state/sessions/migrated-session-disabled.properties");
		assertFalse(migratedSessionFile.exists(), "Migrated session file should NOT exist when persistSessions is false");
		assertTrue(handler.getAllSessions().isEmpty());

		// Clean up
		handler.close();
		removeConfigs(testTarget);
	}

	@Test
	public void shouldRejectReloadWhenModelDirectoryIsUnavailableAndPreserveSnapshot() throws Exception {
		PerElementXmlPersistenceHandler handler = (PerElementXmlPersistenceHandler) this.privilegeHandler
				.getPersistenceHandler();
		Role roleBefore = handler.getRole("AppUser");
		User userBefore = handler.getUser("admin");
		Path tokensDirectory = Path.of(BASE_PATH, "model", "tokens");
		Path backupDirectory = tokensDirectory.resolveSibling("tokens-reload-test-backup");
		Files.move(tokensDirectory, backupDirectory);
		Files.createFile(tokensDirectory);
		try {
			assertThrows(RuntimeException.class, handler::reload);
			assertSame(roleBefore, handler.getRole("AppUser"), "Failed reload must retain the prior role index");
			assertSame(userBefore, handler.getUser("admin"), "Failed reload must retain the prior user index");
		} finally {
			Files.deleteIfExists(tokensDirectory);
			Files.move(backupDirectory, tokensDirectory);
		}
	}

	@Test
	public void shouldNotRecreateMissingModelDirectoryForExistingStore() throws Exception {
		String target = "PerElementMissingModelDirectoryTest";
		removeConfigs(target);
		File basePath = new File("target/" + target);
		Map<String, String> parameters = perElementParameters(basePath, false, true);
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		try {
			handler.initialize(parameters);
			ExternalIdentity identity = new ExternalIdentity("https://issuer.example", "missing-model-directory", false,
					null);
			User created = handler.createOrResolveExternalIdentity(externalUser("missing-directory-user", identity));
			handler.close();

			Path usersDirectory = basePath.toPath().resolve("model/users");
			Files.delete(usersDirectory.resolve(FileHelper.toSafeFilename(created.getUserId()) + ".xml"));
			Files.delete(usersDirectory);

			PerElementXmlPersistenceHandler restarted = new PerElementXmlPersistenceHandler();
			assertThrows(PrivilegeException.class, () -> restarted.initialize(parameters));
			assertFalse(Files.exists(usersDirectory), "Startup must not recreate a missing directory for an existing store");
		} finally {
			handler.close();
			removeConfigs(target);
		}
	}

	@Test
	public void shouldSerializeReloadWithExternalIdentityMutationsAndReaders() throws Exception {
		String target = "PerElementReloadSerializationTest";
		removeConfigs(target);
		PerElementXmlPersistenceHandler handler = new PerElementXmlPersistenceHandler();
		handler.initialize(perElementParameters(new File("target/" + target), false, true));
		ExecutorService executor = Executors.newSingleThreadExecutor();
		try {
			ExternalIdentity identity = new ExternalIdentity("https://issuer.example", "reload-subject", false, null);
			CountDownLatch reloadStarting = new CountDownLatch(1);
			AtomicReference<Thread> reloadThread = new AtomicReference<>();
			Future<Boolean> reload;
			User registered;
			synchronized (handler) {
				reload = executor.submit(() -> {
					reloadThread.set(Thread.currentThread());
					reloadStarting.countDown();
					return handler.reload();
				});
				assertTrue(reloadStarting.await(5, TimeUnit.SECONDS));
				assertThreadBlocked(reloadThread, reload);
				registered = handler.createOrResolveExternalIdentity(externalUser("reload-user", identity));
				handler.updateExternalIdentity(registered.getUserId(), identity.withBlocked(true));
			}
			assertTrue(reload.get(5, TimeUnit.SECONDS));
			User reloaded = handler.getUserById(registered.getUserId());
			assertNotNull(reloaded, "Reload must not lose a concurrently registered identity");
			assertTrue(reloaded.getExternalIdentity().blocked(), "Reload must preserve concurrent authorization changes");
			handler.updateExternalIdentity(registered.getUserId(), identity.withBlocked(false));
			assertEquals(registered.getUserId(), handler.createOrResolveExternalIdentity(
					externalUser("renamed-provider-display", identity)).getUserId(),
					"Reload must not allow the same issuer/subject binding to be registered twice");

			AtomicReference<Thread> readerThread = new AtomicReference<>();
			CountDownLatch readerStarting = new CountDownLatch(1);
			Future<User> reader;
			synchronized (handler) {
				reader = executor.submit(() -> {
					readerThread.set(Thread.currentThread());
					readerStarting.countDown();
					return handler.getUserById(registered.getUserId());
				});
				assertTrue(readerStarting.await(5, TimeUnit.SECONDS));
				assertThreadBlocked(readerThread, reader);
			}
			assertEquals(registered.getUserId(), reader.get(5, TimeUnit.SECONDS).getUserId());
		} finally {
			executor.shutdownNow();
			handler.close();
			removeConfigs(target);
		}
	}

	private static void assertThreadBlocked(AtomicReference<Thread> threadReference, Future<?> operation)
			throws InterruptedException {
		long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(2);
		Thread thread;
		do {
			thread = threadReference.get();
			if (thread != null && thread.getState() == Thread.State.BLOCKED)
				return;
			if (operation.isDone())
				break;
			Thread.sleep(5);
		} while (System.nanoTime() < deadline);
		assertFalse(operation.isDone(), "Operation must wait until the handler monitor is released");
		assertNotNull(thread, "Worker thread should have started");
		assertEquals(Thread.State.BLOCKED, thread.getState(), "Operation must wait for the handler monitor");
	}
}
