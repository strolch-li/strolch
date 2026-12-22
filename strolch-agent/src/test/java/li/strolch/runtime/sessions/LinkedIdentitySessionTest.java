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
package li.strolch.runtime.sessions;

import li.strolch.RuntimeMock;
import li.strolch.agent.impl.InternalStrolchRealm;
import li.strolch.model.audit.Audit;
import li.strolch.privilege.base.AccessDeniedException;
import li.strolch.privilege.model.Certificate;
import li.strolch.privilege.model.Usage;
import li.strolch.privilege.model.internal.ExternalIdentityBinding;
import li.strolch.persistence.api.StrolchTransaction;
import li.strolch.runtime.privilege.PrivilegeHandler;
import li.strolch.utils.helper.FileHelper;
import li.strolch.utils.collections.DateRange;
import org.junit.jupiter.api.Test;

import java.nio.file.Files;
import java.nio.file.Path;
import java.time.ZonedDateTime;
import java.util.Arrays;
import java.util.List;

import static org.junit.jupiter.api.Assertions.*;

public class LinkedIdentitySessionTest {

	@Test
	public void shouldTrackAndRevokeLinkedIdentitySessions() throws Exception {
		String target = "target/linked-identity-session-test";
		Path source = Path.of("target/linked-identity-session-source");
		if (Files.exists(source))
			FileHelper.deleteFile(source.toFile(), true);
		try {
			Path originalSource = Path.of("src/test/resources/containertest");
			try (var paths = Files.walk(originalSource)) {
				for (Path path : paths.toList()) {
					Path destination = source.resolve(originalSource.relativize(path));
					if (Files.isDirectory(path))
						Files.createDirectories(destination);
					else {
						Files.createDirectories(destination.getParent());
						Files.copy(path, destination);
					}
				}
			}

			Path privilegeConfig = source.resolve("config/PrivilegeConfig.xml");
			String config = Files.readString(privilegeConfig);
			String autoPersist = "<Parameter name=\"autoPersistOnUserChangesData\" value=\"true\" />";
			assertTrue(config.contains(autoPersist), "The runtime fixture must expose its privilege parameters");
			String persistenceHandler = "<PersistenceHandler class=\"li.strolch.privilege.handler.XmlPersistenceHandler\"/>";
			assertTrue(config.contains(persistenceHandler), "The runtime fixture must use XML privilege persistence");
			config = config.replace(persistenceHandler, """
					<PersistenceHandler class="li.strolch.privilege.handler.XmlPersistenceHandler">
						<Parameters>
							<Parameter name="externalIdentitiesEnabled" value="true" />
						</Parameters>
					</PersistenceHandler>""");
			Files.writeString(privilegeConfig, config);
			Path rolesFile = source.resolve("config/PrivilegeRoles.xml");
			String roles = Files.readString(rolesFile);
			int agentRoleEnd = roles.indexOf("</Role>");
			assertTrue(agentRoleEnd >= 0, "The runtime fixture must define the agent role");
			String getCertificatesPrivilege = "\t\t<Privilege name=\"PrivilegeAction\" policy=\"DefaultPrivilege\">"
					+ "<Allow>GetCertificates</Allow></Privilege>\n\n";
			Files.writeString(rolesFile,
					roles.substring(0, agentRoleEnd) + getCertificatesPrivilege + roles.substring(agentRoleEnd));
			Path runtimeConfig = source.resolve("config/StrolchConfiguration.xml");
			String components = Files.readString(runtimeConfig);
			String sessionComponent = """

					<Component>
						<name>SessionHandler</name>
						<api>li.strolch.runtime.sessions.StrolchSessionHandler</api>
						<impl>li.strolch.runtime.sessions.DefaultStrolchSessionHandler</impl>
						<depends>PrivilegeHandler</depends>
						<Properties/>
					</Component>
					""";
			assertTrue(components.contains("</env>"), "The runtime fixture must expose its component list");
			Files.writeString(runtimeConfig, components.replace("</env>", sessionComponent + "\n    </env>"));

			try (RuntimeMock runtime = new RuntimeMock(target, source.toString()).mockRuntime()) {
				runtime.startContainer();

				StrolchSessionHandler sessions = runtime.getContainer().getComponent(StrolchSessionHandler.class);
				PrivilegeHandler privileges = runtime.getContainer().getComponent(PrivilegeHandler.class);
				Certificate original = sessions.authenticate("test", "test".toCharArray(), "test", Usage.ANY, false);
				ExternalIdentityBinding binding = new ExternalIdentityBinding("https://idp.example", "runtime-user");
				char[] wrongLinkPassword = "nope".toCharArray();
				assertThrows(AccessDeniedException.class,
						() -> privileges.reauthenticateLocalAccount(original, wrongLinkPassword));
				assertArrayEquals(new char[wrongLinkPassword.length], wrongLinkPassword);
				privileges.reauthenticateLocalAccount(original, "test".toCharArray());
				privileges.linkLocalIdentity(original, binding);
				assertFalse(sessions.isSessionKnown(original.getAuthToken()),
						"Linking must remove the initiating session from runtime tracking");

				Certificate linked = sessions.authenticateLinkedIdentity(binding, "test");
				assertTrue(sessions.isSessionKnown(linked.getAuthToken()));
				assertEquals(original.getUserId(), linked.getUserId());
				assertEquals(original.getUserRoles(), linked.getUserRoles());
				assertEquals(original.getUserGroups(), linked.getUserGroups());

				char[] wrongPassword = "nope".toCharArray();
				assertThrows(AccessDeniedException.class,
						() -> privileges.unlinkLocalIdentity(linked, binding, wrongPassword));
				assertArrayEquals(new char[wrongPassword.length], wrongPassword);

				char[] unlinkPassword = "test".toCharArray();
				privileges.unlinkLocalIdentity(linked, binding, unlinkPassword);
				assertTrue(Arrays.equals(new char[unlinkPassword.length], unlinkPassword),
						"The runtime unlink path must clear its password buffer");
				assertFalse(sessions.isSessionKnown(linked.getAuthToken()),
						"Unlinking must remove linked sessions from runtime tracking");

				Certificate auditReader = sessions.authenticate("test", "test".toCharArray(), "test", Usage.ANY, false);
				InternalStrolchRealm realm = (InternalStrolchRealm) runtime.getContainer().getRealm(auditReader);
				List<Audit> audits;
				DateRange range = new DateRange().from(ZonedDateTime.now().minusMinutes(5))
						.to(ZonedDateTime.now().plusMinutes(5));
				try (StrolchTransaction tx = realm.openTx(auditReader, "audit-test", true)) {
					audits = realm.getAuditTrail().getAllElements(tx, range);
				}
				assertTrue(audits.stream().anyMatch(audit -> "ExternalIdentityLINK".equals(audit.getAction())
						&& (original.getUserId() + ":SUCCESS").equals(audit.getElementAccessed())
						&& "test".equals(audit.getUsername())));
				assertTrue(audits.stream().anyMatch(audit -> "ExternalIdentityLINK".equals(audit.getAction())
						&& (original.getUserId() + ":DENIED").equals(audit.getElementAccessed())
						&& "test".equals(audit.getUsername())));
				assertTrue(audits.stream().anyMatch(audit -> "ExternalIdentityUNLINK".equals(audit.getAction())
						&& (original.getUserId() + ":DENIED").equals(audit.getElementAccessed())
						&& "test".equals(audit.getUsername())));
				assertTrue(audits.stream().anyMatch(audit -> "ExternalIdentityUNLINK".equals(audit.getAction())
						&& (original.getUserId() + ":SUCCESS").equals(audit.getElementAccessed())
						&& "test".equals(audit.getUsername())));
				for (Audit audit : audits) {
					if (audit.getAction() == null || !audit.getAction().startsWith("ExternalIdentity"))
						continue;
					assertFalse(audit.getElementAccessed().contains(binding.issuer()));
					assertFalse(audit.getElementAccessed().contains(binding.subject()));
				}
			}
		} finally {
			FileHelper.deleteFile(source.toFile(), true);
		}
	}
}