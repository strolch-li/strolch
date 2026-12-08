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

import li.strolch.privilege.model.Certificate;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Disabled;
import org.junit.jupiter.api.Test;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;

public class LdapLinuxPrivilegeHandlerTest extends AbstractPrivilegeTest {

	@BeforeAll
	public static void init() throws IOException {
		removeConfigs(LdapLinuxPrivilegeHandlerTest.class.getSimpleName());
		prepareConfigs(LdapLinuxPrivilegeHandlerTest.class.getSimpleName(), "PrivilegeConfigLdapLinuxSvcUser.xml",
				"PrivilegeUsers.xml", "PrivilegeGroups.xml", "PrivilegeRoles.xml");
		Files.copy(new File(SRC_TEST_RESOURCES_CONFIG, "LdapGroupsConfig.json").toPath(),
				new File("target/" + LdapLinuxPrivilegeHandlerTest.class.getSimpleName(),
						"LdapGroupsConfig.json").toPath());
	}

	@BeforeEach
	public void setup() {
		initialize(LdapLinuxPrivilegeHandlerTest.class.getSimpleName(), "PrivilegeConfigLdapLinuxSvcUser.xml");
	}

	@Test
	public void shouldLoadHandler() {
		assertNotNull(this.privilegeHandler);
	}

	@Disabled("This test requires a running LDAP server")
	@Test
	public void shouldLoginTest1() {
		Certificate cert = this.privilegeHandler.authenticate("test1", "test".toCharArray(), false);
		assertNotNull(cert);

		assertEquals("LocationA", cert.getLocation());
		assertEquals("test1@strolch.li", cert.getEmail());
	}

	@Disabled("This test requires a running LDAP server")
	@Test
	public void shouldLoginTest2() {
		Certificate cert = this.privilegeHandler.authenticate("test2", "test".toCharArray(), false);
		assertNotNull(cert);

		assertEquals("LocationA,LocationB", cert.getLocation());
		assertEquals("test2@strolch.li", cert.getEmail());
	}
}
