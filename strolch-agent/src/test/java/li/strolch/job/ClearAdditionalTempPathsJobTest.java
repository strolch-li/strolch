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

package li.strolch.job;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import li.strolch.RuntimeMock;
import li.strolch.agent.api.StrolchAgent;
import li.strolch.runtime.configuration.RuntimeConfiguration;
import li.strolch.utils.helper.FileHelper;
import org.jetbrains.annotations.NotNull;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.time.Duration;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

import static li.strolch.runtime.configuration.RuntimeConfiguration.*;
import static org.junit.jupiter.api.Assertions.*;

public class ClearAdditionalTempPathsJobTest {

	private File targetPath;

	@BeforeEach
	public void setUp() {
		targetPath = new File("target/" + ClearAdditionalTempPathsJobTest.class.getSimpleName());
		if (targetPath.exists())
			deleteRecursive(targetPath);
		if (!targetPath.mkdirs())
			fail("Failed to create target path " + targetPath.getAbsolutePath());
	}

	@AfterEach
	public void tearDown() {
		deleteRecursive(targetPath);
	}

	private void deleteRecursive(File file) {
		File[] files = file.listFiles();
		if (files != null) {
			for (File f : files) {
				deleteRecursive(f);
			}
		}
		if (!file.delete())
			fail("Failed to delete file " + file.getAbsolutePath());
	}

	@Test
	public void shouldGetTempRetention() {
		Map<String, String> values = new HashMap<>();
		values.put(PROP_TEMP_RETENTION_DEFAULT, "P10D");
		values.put(PROP_TEMP_RETENTION_PREFIX + "test", "P1D");

		RuntimeConfiguration config = new RuntimeConfiguration("test", "test", values,
				new File("src/test/resources/configtest/config"), new File("target"), targetPath, Set.of());

		assertEquals(Duration.ofDays(10), config.getTempRetention("default"));
		assertEquals(Duration.ofDays(1), config.getTempRetention("test"));
		assertEquals(Duration.ofDays(10), config.getTempRetention("unknown"));
		assertEquals(0, config.getTempRetentionKeep("default"));
	}

	@Test
	public void shouldGetTempRetentionKeep() {
		Map<String, String> values = new HashMap<>();
		values.put(PROP_TEMP_RETENTION_KEEP_DEFAULT, "5");
		values.put(PROP_TEMP_RETENTION_KEEP_PREFIX + "test", "10");

		RuntimeConfiguration config = new RuntimeConfiguration("test", "test", values,
				new File("src/test/resources/configtest/config"), new File("target"), targetPath, Set.of());

		assertEquals(5, config.getTempRetentionKeep("default"));
		assertEquals(10, config.getTempRetentionKeep("test"));
		assertEquals(5, config.getTempRetentionKeep("unknown"));
	}

	@Test
	public void shouldClearOldFiles() throws Exception {
		try (RuntimeMock runtimeMock = new RuntimeMock(targetPath.getAbsolutePath(),
				"src/test/resources/minimaltest").mockRuntime()) {
			runtimeMock.startContainer();
			StrolchAgent agent = runtimeMock.getAgent();
			RuntimeConfiguration runtimeConfig = agent.getRuntimeConfiguration();

			File tempPath = runtimeConfig.getTempPath();

			// Prepare files
			File prefixDir = new File(tempPath, "test_prefix");
			if (!prefixDir.exists() && !prefixDir.mkdirs())
				throw new IOException("Failed to create prefix dir " + prefixDir.getAbsolutePath());

			File oldFile = createOldFile(prefixDir, "old.txt", 8, 1536);
			String expectedSize = FileHelper.humanizeFileSize(oldFile.length());

			File newFile = new File(prefixDir, "new.txt");
			if (!newFile.createNewFile())
				throw new IOException("Failed to create new file " + newFile.getAbsolutePath());
			Files.write(newFile.toPath(), new byte[512]);

			// Enable deletion
			Map<String, String> properties1 = agent.getRuntimeConfiguration().getAsMap();
			properties1.put(PROP_TEMP_RETENTION_DELETE_ENABLED, "true");
			properties1.put(PROP_TEMP_RETENTION_DEFAULT, "P7D");
			agent.getRuntimeConfiguration().updateProperties(properties1);

			try (LogCapture logs = new LogCapture(ClearTempPathJob.class)) {
				ClearTempPathJob job = new ClearTempPathJob(agent, "test", "test", JobMode.Manual);
				job.execute(null);
				assertTrue(logs.messages().stream().anyMatch(message -> message.contains(expectedSize)));
			}

			// Verify (default retention is P7D)
			assertFalse(oldFile.exists(), "Old file should be deleted");
			assertTrue(newFile.exists(), "New file should still exist");
			assertTrue(prefixDir.exists(), "Prefix dir should still exist");
		}
	}

	@Test
	public void shouldNotDeleteContextPathWhenEmpty() throws Exception {
		try (RuntimeMock runtimeMock = new RuntimeMock(targetPath.getAbsolutePath(),
				"src/test/resources/minimaltest").mockRuntime()) {
			runtimeMock.startContainer();
			StrolchAgent agent = runtimeMock.getAgent();
			RuntimeConfiguration runtimeConfig = agent.getRuntimeConfiguration();

			File tempPath = runtimeConfig.getTempPath();

			// Prepare context directory with sub-directory and old file
			File contextDir = new File(tempPath, "context_test");
			File subDir = new File(contextDir, "sub");
			if (!subDir.mkdirs())
				throw new IOException("Failed to create sub dir " + subDir.getAbsolutePath());

			File oldFile = createOldFile(subDir, "old.txt", 8);

			// Enable deletion
			Map<String, String> properties = agent.getRuntimeConfiguration().getAsMap();
			properties.put(PROP_TEMP_RETENTION_DELETE_ENABLED, "true");
			properties.put(PROP_TEMP_RETENTION_DEFAULT, "P7D");
			agent.getRuntimeConfiguration().updateProperties(properties);

			// Run job
			ClearTempPathJob job = new ClearTempPathJob(agent, "test", "test", JobMode.Manual);
			job.execute(null);

			// Verify: old file and sub directory should be deleted, but context directory must remain
			assertFalse(oldFile.exists(), "Old file should be deleted");
			assertFalse(subDir.exists(), "Empty sub directory should be deleted");
			assertTrue(contextDir.exists(), "Context path should still exist even when empty");
		}
	}

	@Test
	public void shouldKeepAtLeastNFiles() throws Exception {
		try (RuntimeMock runtimeMock = new RuntimeMock(targetPath.getAbsolutePath(),
				"src/test/resources/minimaltest").mockRuntime()) {
			runtimeMock.startContainer();
			StrolchAgent agent = runtimeMock.getAgent();

			// Mock keep property
			Map<String, String> properties = agent.getRuntimeConfiguration().getAsMap();
			properties.put(PROP_TEMP_RETENTION_KEEP_PREFIX + "keep_test", "2");
			agent.getRuntimeConfiguration().updateProperties(properties);

			File tempPath = agent.getRuntimeConfiguration().getTempPath();

			// Prepare files
			File prefixDir = new File(tempPath, "keep_test");
			if (!prefixDir.exists() && !prefixDir.mkdirs())
				throw new IOException("Failed to create prefix dir " + prefixDir.getAbsolutePath());

			// Create 3 old files
			File old1 = createOldFile(prefixDir, "old1.txt", 10);
			File old2 = createOldFile(prefixDir, "old2.txt", 9);
			File old3 = createOldFile(prefixDir, "old3.txt", 8);

			// Enable deletion
			properties.put(PROP_TEMP_RETENTION_DELETE_ENABLED, "true");
			properties.put(PROP_TEMP_RETENTION_DEFAULT, "P7D");
			agent.getRuntimeConfiguration().updateProperties(properties);

			// Run job
			ClearTempPathJob job = new ClearTempPathJob(agent, "test", "test", JobMode.Manual);
			job.execute(null);

			// Verify: old2 and old3 should be kept because keep=2 (and they are newer than old1)
			assertFalse(old1.exists(), "old1 should be deleted (oldest)");
			assertTrue(old2.exists(), "old2 should be kept (one of the 2 newest)");
			assertTrue(old3.exists(), "old3 should be kept (one of the 2 newest)");
		}
	}

	@NotNull
	private static File createOldFile(File prefixDir, String file, int days) throws IOException {
		return createOldFile(prefixDir, file, days, 0);
	}

	private static File createOldFile(File prefixDir, String file, int days, int size) throws IOException {
		File old3 = new File(prefixDir, file);
		if (!old3.createNewFile())
			throw new IOException("Failed to create old file " + old3.getAbsolutePath());
		Files.write(old3.toPath(), new byte[size]);
		if (!old3.setLastModified(System.currentTimeMillis() - Duration.ofDays(days).toMillis()))
			throw new IOException("Failed to set last modified date on old file " + old3.getAbsolutePath());
		return old3;
	}

	@Test
	public void shouldKeepAtLeastNRootFiles() throws Exception {
		try (RuntimeMock runtimeMock = new RuntimeMock(targetPath.getAbsolutePath(),
				"src/test/resources/minimaltest").mockRuntime()) {
			runtimeMock.startContainer();
			StrolchAgent agent = runtimeMock.getAgent();

			// Mock keep property for default
			Map<String, String> properties = agent.getRuntimeConfiguration().getAsMap();
			properties.put(PROP_TEMP_RETENTION_KEEP_DEFAULT, "1");
			agent.getRuntimeConfiguration().updateProperties(properties);

			File tempPath = agent.getRuntimeConfiguration().getTempPath();

			// Create 2 old files in root
			File old1 = createOldFile(tempPath, "old1.txt", 10);
			File old2 = createOldFile(tempPath, "old2.txt", 9);

			// Enable deletion
			properties.put(PROP_TEMP_RETENTION_DELETE_ENABLED, "true");
			properties.put(PROP_TEMP_RETENTION_DEFAULT, "P7D");
			agent.getRuntimeConfiguration().updateProperties(properties);

			// Run job
			ClearTempPathJob job = new ClearTempPathJob(agent, "test", "test", JobMode.Manual);
			job.execute(null);

			// Verify: old2 should be kept because keep=1
			assertFalse(old1.exists(), "old1 should be deleted (oldest)");
			assertTrue(old2.exists(), "old2 should be kept (newest)");
		}
	}

	@Test
	public void shouldSimulateDeletion() throws Exception {
		try (RuntimeMock runtimeMock = new RuntimeMock(targetPath.getAbsolutePath(),
				"src/test/resources/minimaltest").mockRuntime()) {
			runtimeMock.startContainer();
			StrolchAgent agent = runtimeMock.getAgent();

			// Ensure deletion is disabled (default)
			Map<String, String> properties = agent.getRuntimeConfiguration().getAsMap();
			properties.put(PROP_TEMP_RETENTION_DELETE_ENABLED, "false");
			agent.getRuntimeConfiguration().updateProperties(properties);

			File tempPath = agent.getRuntimeConfiguration().getTempPath();

			// Create old file
			File oldFile = createOldFile(tempPath, "old1.txt", 100, 2048);
			String expectedSize = FileHelper.humanizeFileSize(oldFile.length());

			try (LogCapture logs = new LogCapture(ClearTempPathJob.class)) {
				ClearTempPathJob job = new ClearTempPathJob(agent, "test", "test", JobMode.Manual);
				job.execute(null);
				assertTrue(logs.messages().stream().anyMatch(message -> message.contains(expectedSize)));
			}

			// Verify: old file should still exist because we are in simulation mode
			assertTrue(oldFile.exists(), "old file should still exist in simulation mode");
		}
	}

	@Test
	public void shouldLogSimulationSummaryForEachPrefixAndRootFiles() throws Exception {
		try (RuntimeMock runtimeMock = new RuntimeMock(targetPath.getAbsolutePath(),
				"src/test/resources/minimaltest").mockRuntime()) {
			runtimeMock.startContainer();
			StrolchAgent agent = runtimeMock.getAgent();
			Map<String, String> properties = agent.getRuntimeConfiguration().getAsMap();
			properties.put(PROP_TEMP_RETENTION_DELETE_ENABLED, "false");
			properties.put(PROP_TEMP_RETENTION_DEFAULT, "P7D");
			agent.getRuntimeConfiguration().updateProperties(properties);

			File tempPath = agent.getRuntimeConfiguration().getTempPath();
			File firstPrefix = new File(tempPath, "first_prefix");
			File secondPrefix = new File(tempPath, "second_prefix");
			File emptyDirectory = new File(firstPrefix, "empty");
			assertTrue(emptyDirectory.mkdirs());
			assertTrue(secondPrefix.mkdir());
			File oldPrefixFile = createOldFile(firstPrefix, "old-prefix.txt", 100, 2048);
			File oldRootFile = createOldFile(tempPath, "old-root.txt", 100, 1024);

			try (LogCapture logs = new LogCapture(ClearTempPathJob.class)) {
				new ClearTempPathJob(agent, "test", "test", JobMode.Manual).execute(null);

				List<String> messages = logs.messages();
				assertTrue(messages.stream().anyMatch(message -> message.contains(
						"would have cleared 1 files") && message.contains(firstPrefix.getAbsolutePath()) &&
						message.contains("1 empty directories")));
				assertTrue(messages.stream().anyMatch(message -> message.contains(
						"No old data to clear in temp path " + secondPrefix.getAbsolutePath())));
				assertTrue(messages.stream().anyMatch(message -> message.contains(
						"would have cleared 2 files") && message.contains(tempPath.getAbsolutePath()) &&
						message.contains("1 empty directories")));
				assertNoPerItemRemovalMessages(messages);
			}

			assertTrue(oldPrefixFile.exists(), "Prefix file should remain in simulation mode");
			assertTrue(oldRootFile.exists(), "Root file should remain in simulation mode");
			assertTrue(emptyDirectory.exists(), "Empty directory should remain in simulation mode");
		}
	}

	@Test
	public void shouldLogSimulationSummaryForAdditionalTempPaths() throws Exception {
		try (RuntimeMock runtimeMock = new RuntimeMock(targetPath.getAbsolutePath(),
				"src/test/resources/minimaltest").mockRuntime()) {
			runtimeMock.startContainer();
			StrolchAgent agent = runtimeMock.getAgent();
			File customTempPath = new File(targetPath, "custom_temp");
			File emptyDirectory = new File(customTempPath, "empty");
			assertTrue(emptyDirectory.mkdirs());
			File oldFile = createOldFile(customTempPath, "old.txt", 100, 2048);

			Map<String, String> properties = agent.getRuntimeConfiguration().getAsMap();
			properties.put(PROP_TEMP_RETENTION_DELETE_ENABLED, "false");
			properties.put(PROP_CLEAR_TEMP_PATH_IDS, "custom");
			properties.put(PROP_CLEAR_TEMP_PATH_PREFIX + "custom.path", customTempPath.getAbsolutePath());
			properties.put(PROP_CLEAR_TEMP_PATH_PREFIX + "custom.retention", "P7D");
			agent.getRuntimeConfiguration().updateProperties(properties);

			try (LogCapture logs = new LogCapture(ClearAdditionalTempPathsJob.class)) {
				new ClearAdditionalTempPathsJob(agent, "test", "test", JobMode.Manual).execute(null);

				List<String> messages = logs.messages();
				assertTrue(messages.stream().anyMatch(message -> message.contains(
						"would have cleared 1 files") && message.contains(customTempPath.getAbsolutePath()) &&
						message.contains("1 empty directories")));
				assertNoPerItemRemovalMessages(messages);
			}

			assertTrue(oldFile.exists(), "File should remain in simulation mode");
			assertTrue(emptyDirectory.exists(), "Empty directory should remain in simulation mode");
		}
	}

	private static void assertNoPerItemRemovalMessages(List<String> messages) {
		assertFalse(messages.stream().anyMatch(message -> message.contains("Would delete old temp file")));
		assertFalse(messages.stream().anyMatch(message -> message.contains("Would delete empty temp directory")));
	}

	@Test
	public void shouldClearArbitraryTempPaths() throws Exception {
		try (RuntimeMock runtimeMock = new RuntimeMock(targetPath.getAbsolutePath(),
				"src/test/resources/minimaltest").mockRuntime()) {
			runtimeMock.startContainer();
			StrolchAgent agent = runtimeMock.getAgent();

			File customTempPath = new File(targetPath, "custom_temp");
			if (!customTempPath.mkdirs())
				fail("Failed to create custom temp path " + customTempPath.getAbsolutePath());

			File oldFile = createOldFile(customTempPath, "old1.txt", 10, 3072);
			String expectedSize = FileHelper.humanizeFileSize(oldFile.length());

			Map<String, String> properties = agent.getRuntimeConfiguration().getAsMap();
			properties.put(PROP_TEMP_RETENTION_DELETE_ENABLED, "true");
			properties.put(PROP_CLEAR_TEMP_PATH_IDS, "custom");
			properties.put(PROP_CLEAR_TEMP_PATH_PREFIX + "custom.path", customTempPath.getAbsolutePath());
			properties.put(PROP_CLEAR_TEMP_PATH_PREFIX + "custom.retention", "P7D");
			agent.getRuntimeConfiguration().updateProperties(properties);

			try (LogCapture logs = new LogCapture(ClearAdditionalTempPathsJob.class)) {
				ClearAdditionalTempPathsJob job = new ClearAdditionalTempPathsJob(agent, "test", "test",
						JobMode.Manual);
				job.execute(null);
				assertTrue(logs.messages().stream().anyMatch(message -> message.contains(expectedSize)));
			}

			assertFalse(oldFile.exists(), "Old file in custom temp path should be deleted");
		}
	}

	private static class LogCapture implements AutoCloseable {
		private final Logger logger;
		private final Level previousLevel;
		private final ListAppender<ILoggingEvent> appender;

		private LogCapture(Class<?> loggerClass) {
			this.logger = (Logger) LoggerFactory.getLogger(loggerClass);
			this.previousLevel = this.logger.getLevel();
			this.appender = new ListAppender<>();
			this.appender.start();
			this.logger.setLevel(Level.INFO);
			this.logger.addAppender(this.appender);
		}

		private List<String> messages() {
			return this.appender.list.stream().map(ILoggingEvent::getFormattedMessage).toList();
		}

		@Override
		public void close() {
			this.logger.detachAppender(this.appender);
			this.appender.stop();
			this.logger.setLevel(this.previousLevel);
		}
	}
}
