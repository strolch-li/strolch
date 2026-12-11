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

package li.strolch.testbase.runtime;

import li.strolch.agent.api.ComponentContainer;
import li.strolch.agent.api.StrolchRealm;
import li.strolch.handler.operationslog.OperationsLog;
import li.strolch.model.Locator;
import li.strolch.model.log.LogMessage;
import li.strolch.model.log.LogMessageState;
import li.strolch.model.log.LogSeverity;
import li.strolch.persistence.api.LogMessageDao;
import li.strolch.persistence.api.StrolchTransaction;
import li.strolch.privilege.model.Certificate;
import li.strolch.runtime.privilege.PrivilegeHandler;

import java.util.Arrays;
import java.util.List;
import java.util.ResourceBundle;

import static java.util.stream.Collectors.toList;
import static li.strolch.model.Tags.AGENT;
import static li.strolch.runtime.StrolchConstants.SYSTEM_USER_AGENT;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;

public class LogMessagesTestRunner {

	private static final int MAX_MESSAGES = 100;

	private final ComponentContainer container;
	private final String realmName;
	private final OperationsLog operationsLog;
	private final Certificate certificate;

	public LogMessagesTestRunner(ComponentContainer container, String realmName) {
		this.container = container;
		this.realmName = realmName;
		this.operationsLog = this.container.getComponent(OperationsLog.class);
		this.operationsLog.setMaxMessages(MAX_MESSAGES);

		PrivilegeHandler privilegeHandler = this.container.getPrivilegeHandler();
		this.certificate = privilegeHandler.authenticate("test", "test".toCharArray());
	}

	public void runLogMessagesTest() {
		try {
			RuntimeException ex = new RuntimeException();
			ResourceBundle bundle = ResourceBundle.getBundle("li-strolch-testbase");
			LogMessage logMessage = new LogMessage(this.realmName, SYSTEM_USER_AGENT,
					Locator.valueOf(AGENT, "li.strolch.testbase", LogMessagesTestRunner.class.getName()),
					LogSeverity.Exception, LogMessageState.Information, bundle, "test-message")
					.withException(ex)
					.value("reason", ex);
			this.operationsLog.addMessage(logMessage);

			// default is async persisting...
			while (this.operationsLog.isQueueNotEmpty())
				//noinspection BusyWait
				Thread.sleep(100L);

			StrolchRealm realm = this.container.getRealm(this.realmName);

			if (realm.getMode().isTransient()) {
				List<LogMessage> messages = this.operationsLog.getMessages(realmName);
				assertEquals(2, messages.size());
			} else {
				try (StrolchTransaction tx = realm.openTx(this.certificate, "test", true)) {
					LogMessageDao logMessageDao = tx.getPersistenceHandler().getLogMessageDao(tx);
					List<LogMessage> logMessages = logMessageDao.queryLatest(this.realmName, Integer.MAX_VALUE, 0);
					assertEquals(2, logMessages.size());

					LogMessage m = logMessages.getFirst();
					assertEquals(logMessage.getId(), m.getId());
					assertEquals(logMessage.getRealm(), m.getRealm());
					assertEquals(logMessage.getLocator(), m.getLocator());
					assertEquals(logMessage.getZonedDateTime(), m.getZonedDateTime());
					assertEquals(logMessage.getSeverity(), m.getSeverity());
					assertEquals(logMessage.getUsername(), m.getUsername());
					assertEquals(logMessage.getStackTrace(), m.getStackTrace());
					assertEquals(logMessage.getKey(), m.getKey());
					assertEquals(logMessage.getMessage(), m.getMessage());
					assertEquals(logMessage.getValues(), m.getValues());
				}
			}

			// initialize with the existing message IDs
			List<String> ids = this.operationsLog
					.getMessages(this.realmName)
					.stream()
					.map(LogMessage::getId)
					.collect(toList());

			for (int i = 0; i < MAX_MESSAGES * 2; i++) {
				LogMessage m = new LogMessage(this.realmName, SYSTEM_USER_AGENT,
						Locator.valueOf(AGENT, "li.strolch.testbase", LogMessagesTestRunner.class.getName()),
						LogSeverity.Exception, LogMessageState.Information, bundle, "test-message").value("reason",
						String.valueOf(i));
				this.operationsLog.addMessage(m);
				ids.add(m.getId());
			}

			// default is async persisting...
			while (this.operationsLog.isQueueNotEmpty())
				//noinspection BusyWait
				Thread.sleep(100L);

			int trimSize = (int) (MAX_MESSAGES * 0.1);
			int expectedSize = MAX_MESSAGES - trimSize + 2; // +2 => startup and first message

			if (realm.getMode().isTransient()) {
				List<LogMessage> messages = this.operationsLog.getMessages(this.realmName);
				assertEquals(expectedSize, messages.size());
			} else {

				try (StrolchTransaction tx = realm.openTx(this.certificate, "test", true)) {
					LogMessageDao logMessageDao = tx.getPersistenceHandler().getLogMessageDao(tx);
					List<String> actualIds = logMessageDao
							.queryLatest(this.realmName, Integer.MAX_VALUE, 0)
							.stream()
							.map(LogMessage::getId)
							.sorted()
							.toList();
					assertEquals(expectedSize, actualIds.size());
					List<String> expectedIds = ids.subList(ids.size() - expectedSize, ids.size());
					assertEquals(expectedIds, actualIds);
				}
			}

			// add a few more messages
			LogMessage logMessage1 = new LogMessage(this.realmName, SYSTEM_USER_AGENT,
					Locator.valueOf(AGENT, "test", "@1"), LogSeverity.Error, LogMessageState.Active, bundle,
					"test-message");
			LogMessage logMessage2 = new LogMessage(this.realmName, SYSTEM_USER_AGENT,
					Locator.valueOf(AGENT, "test", "@2"), LogSeverity.Error, LogMessageState.Active, bundle,
					"test-message");
			LogMessage logMessage3 = new LogMessage(this.realmName, SYSTEM_USER_AGENT,
					Locator.valueOf(AGENT, "test", "@3"), LogSeverity.Error, LogMessageState.Active, bundle,
					"test-message");

			this.operationsLog.addMessage(logMessage1);
			this.operationsLog.addMessage(logMessage2);
			this.operationsLog.addMessage(logMessage3);

			// update state of element
			this.operationsLog.updateState(this.realmName, logMessage1.getLocator(), LogMessageState.Inactive);

			while (this.operationsLog.isQueueNotEmpty())
				//noinspection BusyWait
				Thread.sleep(100L);

			assertEquals(LogMessageState.Inactive, logMessage1.getState());

			this.operationsLog.updateState(this.realmName, logMessage1.getId(), LogMessageState.Active);
			while (this.operationsLog.isQueueNotEmpty())
				//noinspection BusyWait
				Thread.sleep(100L);
			assertEquals(LogMessageState.Active, logMessage1.getState());

			while (this.operationsLog.isQueueNotEmpty())
				//noinspection BusyWait
				Thread.sleep(100L);

			// now try and remove a single element
			this.operationsLog.removeMessage(logMessage1);
			while (this.operationsLog.isQueueNotEmpty())
				//noinspection BusyWait
				Thread.sleep(100L);
			assertFalse(this.operationsLog.getMessagesFor(this.realmName, logMessage1.getLocator()).isPresent());

			// now remove bulk
			List<LogMessage> toRemove = Arrays.asList(logMessage2, logMessage3);
			this.operationsLog.removeMessages(toRemove);

			while (this.operationsLog.isQueueNotEmpty())
				//noinspection BusyWait
				Thread.sleep(100L);

			// assert all are removed
			if (realm.getMode().isTransient()) {
				List<LogMessage> messages = this.operationsLog.getMessages(this.realmName);
				assertFalse(messages.contains(logMessage1));
				assertFalse(messages.contains(logMessage2));
				assertFalse(messages.contains(logMessage3));
			} else {
				try (StrolchTransaction tx = realm.openTx(this.certificate, "test", true)) {
					LogMessageDao logMessageDao = tx.getPersistenceHandler().getLogMessageDao(tx);
					List<String> logMessageIds = logMessageDao
							.queryLatest(this.realmName, Integer.MAX_VALUE, 0)
							.stream()
							.map(LogMessage::getId)
							.sorted()
							.toList();
					assertFalse(logMessageIds.contains(logMessage1.getId()));
					assertFalse(logMessageIds.contains(logMessage2.getId()));
					assertFalse(logMessageIds.contains(logMessage3.getId()));
				}
			}

		} catch (InterruptedException _) {
			Thread.currentThread().interrupt();
			throw new IllegalStateException("Interrupted!");
		}
	}
}
