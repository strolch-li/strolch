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
package li.strolch.command;

import li.strolch.agent.api.ComponentContainer;
import li.strolch.agent.api.StrolchRealm;
import li.strolch.persistence.api.StrolchTransaction;
import li.strolch.privilege.model.Certificate;
import li.strolch.service.api.Command;
import li.strolch.service.api.ServiceHandler;
import li.strolch.testbase.runtime.RuntimeMock;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.io.File;

import static li.strolch.service.test.AbstractRealmServiceTest.*;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.containsString;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * @author Robert von Burg <eitch@eitchnet.ch>
 */
public abstract class AbstractRealmCommandTest {

	protected RuntimeMock runtimeMock;
	protected Certificate certificate;

	protected String getUsername() {
		return "test";
	}

	@BeforeEach
	public void beforeSuper() throws Exception {
		dropSchema(getClass().getSimpleName(), "jdbc:postgresql://localhost/cacheduserdb", "cacheduser", "test");

		File rootPath = new File(RUNTIME_PATH, getClass().getSimpleName());
		File configSrc = new File(CONFIG_SRC);
		this.runtimeMock = new RuntimeMock();
		this.runtimeMock.mockRuntime(rootPath, configSrc);
		this.runtimeMock.startContainer();

		this.certificate = this.runtimeMock
				.getPrivilegeHandler()
				.authenticate(getUsername(), getUsername().toCharArray());
		importFromXml(REALM_CACHED, this.certificate, getServiceHandler());
		importFromXml(REALM_ECLIPSE_STORE, this.certificate, getServiceHandler());
	}

	@AfterEach
	public void afterSuper() {
		if (this.runtimeMock != null)
			this.runtimeMock.destroyRuntime();
	}

	public ServiceHandler getServiceHandler() {
		return this.runtimeMock.getContainer().getComponent(ServiceHandler.class);
	}

	protected abstract Command getCommandInstance(StrolchTransaction tx);

	protected abstract void validateAfterCommand(StrolchTransaction tx);

	protected abstract void validateAfterCommandFailed(StrolchTransaction tx);

	protected void doCommandAsFail(String realmName) {
		StrolchRealm realm = this.runtimeMock.getContainer().getRealm(realmName);
		boolean caught = false;
		try (StrolchTransaction tx = realm.openTx(this.certificate, "test", false)) {
			Command command = getCommandInstance(tx);
			FailCommandFacade commandFacade = new FailCommandFacade(this.runtimeMock.getContainer(), tx, command);

			tx.addCommand(commandFacade);
			tx.commitOnClose();
		} catch (RuntimeException e) {
			assertThat(e.getMessage(), containsString("Fail on purpose after do command!"));
			caught = true;
		}
		assertTrue(caught);

		try (StrolchTransaction tx = realm.openTx(this.certificate, "test", true)) {
			validateAfterCommandFailed(tx);
		}
	}

	protected void doCommand(String realmName) {
		StrolchRealm realm = this.runtimeMock.getContainer().getRealm(realmName);
		try (StrolchTransaction tx = realm.openTx(certificate, "test", false)) {
			Command command = getCommandInstance(tx);
			tx.addCommand(command);
			tx.commitOnClose();
		}

		try (StrolchTransaction tx = realm.openTx(this.certificate, "test", true)) {
			validateAfterCommand(tx);
		}
	}

	@Test
	public void shouldDoCommandTransient() {
		doCommandAsFail(REALM_TRANSIENT);
		doCommand(REALM_TRANSIENT);
	}

	@Test
	public void shouldDoCommandCached() {
		doCommandAsFail(REALM_CACHED);
		doCommand(REALM_CACHED);
	}

	@Test
	public void shouldDoCommandEclipseStore() {
		doCommandAsFail(REALM_ECLIPSE_STORE);
		doCommand(REALM_ECLIPSE_STORE);
	}

	private static class FailCommandFacade extends Command {

		private final Command command;

		/**
		 *
		 */
		public FailCommandFacade(ComponentContainer container, StrolchTransaction tx, Command command) {
			super(tx);
			this.command = command;
		}

		@Override
		public void validate() {
			this.command.validate();
		}

		@Override
		public void doCommand() {
			this.command.doCommand();
			throw new RuntimeException("Fail on purpose after do command!");
		}

		@Override
		public void undo() {
			this.command.undo();
		}
	}
}
