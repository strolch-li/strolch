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
import li.strolch.privilege.base.ExternalIdentityPendingException;
import li.strolch.privilege.base.NotAuthenticatedException;
import li.strolch.privilege.handler.PrivilegeHandler;
import li.strolch.privilege.helper.PrivilegeInitializer;
import li.strolch.privilege.model.Certificate;
import li.strolch.privilege.model.Group;
import li.strolch.privilege.model.UserState;
import li.strolch.privilege.model.internal.ExternalIdentity;
import li.strolch.privilege.model.internal.User;
import li.strolch.privilege.model.internal.UserHistory;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

public class ExternalIdentityGroupMappingTest extends AbstractPrivilegeTest {

	private static final String TARGET_DST = ExternalIdentityGroupMappingTest.class.getSimpleName();

	@BeforeAll
	public static void init() {
		removeConfigs(TARGET_DST);
	}

	@AfterAll
	public static void destroy() {
		removeConfigs(TARGET_DST);
	}

	@Test
	public void persistsGroupAccessAndRevokesSessionsInBothXmlStores() throws Exception {
		for (boolean perElement : List.of(false, true))
			verifyGroupAccess(perElement);
	}

	private void verifyGroupAccess(boolean perElement) throws Exception {
		String storeName = perElement ? "per-element" : "monolithic";
		Path configFile = prepareRuntime(storeName, perElement);
		PrivilegeHandler handler = startHandler(configFile);
		String userId;
		try {
			ExternalIdentity identity = new ExternalIdentity("https://idp.example", "group-subject-" + storeName, false,
					null);
			String username = "oidc-group-" + storeName;
			User registered = handler.registerExternalIdentity(newExternalCandidate(username, identity));
			userId = registered.getUserId();

			assertThrows(AccessDeniedException.class,
					() -> handler.authenticateExternalIdentity(userId, Set.of("MissingGroup"), Set.of(), "test", false));
			Group unknownRoleGroup = new Group("UnknownRoleGroup", Set.of("MissingRole"), Map.of());
			handler.getPersistenceHandler().addGroup(unknownRoleGroup);
			try {
				assertThrows(AccessDeniedException.class,
						() -> handler.authenticateExternalIdentity(userId, Set.of("UnknownRoleGroup"), Set.of(), "test",
								false));
			} finally {
				handler.getPersistenceHandler().removeGroup(unknownRoleGroup.name());
			}
			Certificate first = handler.authenticateExternalIdentity(userId, Set.of("AppSuperUser"), Set.of(), "test",
					false);
			assertEquals(Set.of("AppSuperUser"), first.getUserGroups());
			assertTrue(first.hasGroup("AppSuperUser"));
			assertNotNull(handler.validate(first.getAuthToken()));
			Certificate legacyRoleMapping = handler.authenticateExternalIdentity(userId, Set.of("AppUser"), "test",
					false);
			assertEquals(Set.of("AppSuperUser"), legacyRoleMapping.getUserGroups(),
					"The role-only API must preserve existing mapped groups");

			assertThrows(ExternalIdentityPendingException.class,
					() -> handler.authenticateExternalIdentity(userId, Set.of("GroupA"), Set.of(), "test", false));
			assertThrows(NotAuthenticatedException.class, () -> handler.validate(first.getAuthToken()),
					"A mapped group change must revoke sessions even if the new group is pending");

			User overridden = handler.updateExternalIdentity(userId,
					handler.getPersistenceHandler().getUserById(userId).getExternalIdentity().withRoleOverride(Set.of()));
			assertTrue(overridden.getGroups().isEmpty(), "A manual role override replaces mapped group membership");
			assertThrows(ExternalIdentityPendingException.class,
					() -> handler.authenticateExternalIdentity(userId, Set.of("AppSuperUser"), Set.of(), "test", false),
					"An empty manual override must take precedence over group-derived roles");

			User cleared = handler.updateExternalIdentity(userId,
					overridden.getExternalIdentity().clearRoleOverride());
			assertEquals(Set.of("AppSuperUser"), cleared.getGroups());
			Certificate restored = handler.authenticateExternalIdentity(userId, Set.of("AppSuperUser"), Set.of(), "test",
					false);
			assertTrue(restored.hasGroup("AppSuperUser"));

		} finally {
			handler.stop();
		}

		PrivilegeHandler reloadedHandler = startHandler(configFile);
		try {
			User reloaded = reloadedHandler.getPersistenceHandler().getUserById(userId);
			assertEquals(Set.of("AppSuperUser"), reloaded.getExternalIdentity().mappedGroups());
			assertEquals(Set.of("AppSuperUser"), reloaded.getGroups());
			Certificate afterRestart = reloadedHandler.authenticateExternalIdentity(userId, Set.of("AppSuperUser"),
					Set.of(),
					"test", false);
			assertTrue(afterRestart.hasGroup("AppSuperUser"));

			reloadedHandler.updateExternalIdentity(userId, reloaded.getExternalIdentity().withBlocked(true));
			assertThrows(AccessDeniedException.class,
					() -> reloadedHandler.authenticateExternalIdentity(userId, Set.of("AppSuperUser"), Set.of(), "test",
							false));
			assertFalse(reloadedHandler.getPersistenceHandler()
					.getUserById(userId)
					.getGroups()
					.contains("AppSuperUser"));
			assertThrows(NotAuthenticatedException.class,
					() -> reloadedHandler.validate(afterRestart.getAuthToken()));
		} finally {
			reloadedHandler.stop();
		}
	}

	private Path prepareRuntime(String storeName, boolean perElement) throws Exception {
		Path runtime = Path.of("target", TARGET_DST, storeName);
		Files.createDirectories(runtime);
		for (String name : List.of("PrivilegeUsers.xml", "PrivilegeGroups.xml", "PrivilegeRoles.xml",
				"PrivilegeTokens.xml")) {
			Path source = Path.of(SRC_TEST_RESOURCES_CONFIG, name);
			if (Files.exists(source))
				Files.copy(source, runtime.resolve(name));
		}

		String configName = perElement ? "PrivilegeConfigPerElement.xml" : "PrivilegeConfig.xml";
		String config = Files.readString(Path.of(SRC_TEST_RESOURCES_CONFIG, configName))
				.replace("target/${target}", runtime.toAbsolutePath().toString())
				.replace("name=\"persistSessions\" value=\"true\"",
						"name=\"persistSessions\" value=\"false\"");
		if (perElement) {
			config = config.replace("<Parameter name=\"verbose\" value=\"false\"/>",
					"<Parameter name=\"verbose\" value=\"false\"/>\n"
							+ "                <Parameter name=\"externalIdentitiesEnabled\" value=\"true\"/>");
		} else {
			config = config.replace("<Parameter name=\"tokensXmlFile\" value=\"PrivilegeTokens.xml\"/>",
					"<Parameter name=\"tokensXmlFile\" value=\"PrivilegeTokens.xml\"/>\n"
							+ "                    <Parameter name=\"externalIdentitiesEnabled\" value=\"true\"/>");
		}
		Path targetConfig = runtime.resolve(configName);
		Files.writeString(targetConfig, config);
		return targetConfig;
	}

	private PrivilegeHandler startHandler(Path configFile) {
		return new PrivilegeInitializer(true, executorService).initializeFromXml(configFile.toFile());
	}

	private static User newExternalCandidate(String username, ExternalIdentity identity) {
		return new User(null, username, null, "External", "User", UserState.REMOTE, Set.of(), Set.of(), Locale.ROOT,
				Map.of(), false, UserHistory.EMPTY, identity, 0);
	}
}