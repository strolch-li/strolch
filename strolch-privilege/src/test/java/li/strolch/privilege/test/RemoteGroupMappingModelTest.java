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

import li.strolch.privilege.helper.GroupsAndRoles;
import li.strolch.privilege.helper.RemoteGroupMappingModel;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

public class RemoteGroupMappingModelTest extends AbstractPrivilegeTest {

	private static final String TARGET_DST = RemoteGroupMappingModelTest.class.getSimpleName();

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
	public void setup() {
		initialize(TARGET_DST, "PrivilegeConfig.xml");
	}

	@Test
	public void allowsGroupMappingsWithoutGroupConfigs() throws Exception {
		RemoteGroupMappingModel model = loadConfig("""
				{
				  "groupMappings": {
				    "intruvia-admins": "GroupA"
				  }
				}
				""");

		GroupsAndRoles mapped = model.mapRemoteGroupsToStrolch("oidc-user", Set.of("intruvia-admins"));
		assertEquals(Set.of("GroupA"), mapped.groups());
		assertEquals(Set.of(), mapped.roles());
	}

	@Test
	public void mapsConfiguredAndSameNameGroupsAndDirectRoles() throws Exception {
		RemoteGroupMappingModel model = loadConfig("""
				{
				  "groupMappings": {
				    "intruvia-admins": "AppSuperUser"
				  },
				  "groupConfigs": {
				    "intruvia-viewer": {
				      "roles": ["AppUser", "MyRole"]
				    }
				  }
				}
				""");

		GroupsAndRoles mapped = model.mapRemoteGroupsToStrolch("oidc-user",
				Set.of("intruvia-admins", "AppSuperUser", "intruvia-viewer"));
		assertEquals(Set.of("AppSuperUser"), mapped.groups());
		assertEquals(Set.of("AppUser", "MyRole"), mapped.roles());
	}

	@Test
	public void loadsExistingLdapGroupConfiguration() throws Exception {
		RemoteGroupMappingModel model = new RemoteGroupMappingModel(this.privilegeHandler.getPersistenceHandler());
		Path configFile = Path.of(SRC_TEST_RESOURCES_CONFIG, "LdapGroupsConfig.json");
		model.loadJsonConfig("ldap", null, configFile.toAbsolutePath().toString());

		GroupsAndRoles mapped = model.mapRemoteGroupsToStrolch("ldap-user",
				Set.of("some_admin_group", "admin_group"));
		assertTrue(mapped.groups().contains("GroupA"));
		assertTrue(mapped.roles().contains("StrolchAdmin"));
	}

	@Test
	public void rejectsMalformedGroupMappingConfiguration() throws Exception {
		Path malformedConfig = writeConfig("{ broken json");
		RemoteGroupMappingModel model = new RemoteGroupMappingModel(this.privilegeHandler.getPersistenceHandler());
		assertThrows(IllegalStateException.class,
				() -> model.loadJsonConfig("intruvia", null, malformedConfig.toAbsolutePath().toString()));

		Path invalidGroupConfigs = writeConfig("{\"groupConfigs\": []}");
		assertThrows(IllegalStateException.class,
				() -> model.loadJsonConfig("intruvia", null, invalidGroupConfigs.toAbsolutePath().toString()));
	}

	private RemoteGroupMappingModel loadConfig(String json) throws Exception {
		Path configFile = writeConfig(json);
		RemoteGroupMappingModel model = new RemoteGroupMappingModel(this.privilegeHandler.getPersistenceHandler());
		model.loadJsonConfig("intruvia", null, configFile.toAbsolutePath().toString());
		return model;
	}

	private Path writeConfig(String json) throws Exception {
		Path configFile = Path.of("target", TARGET_DST, "OidcGroupsConfig.json");
		Files.writeString(configFile, json);
		return configFile;
	}
}