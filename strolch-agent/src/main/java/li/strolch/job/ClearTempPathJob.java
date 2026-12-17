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

import li.strolch.agent.api.StrolchAgent;
import li.strolch.privilege.model.PrivilegeContext;
import li.strolch.runtime.configuration.RuntimeConfiguration;
import li.strolch.utils.helper.FileHelper;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;
import java.util.concurrent.TimeUnit;

/**
 * A job to clear old data in the temp path defined in the {@link RuntimeConfiguration}.
 *
 * @author Robert von Burg <eitch@eitchnet.ch>
 */
public class ClearTempPathJob extends StrolchJob {

	private static final Logger logger = LoggerFactory.getLogger(ClearTempPathJob.class);

	public ClearTempPathJob(StrolchAgent agent, String id, String name, JobMode jobMode) {
		super(agent, id, name, jobMode);
	}

	public ClearTempPathJob(StrolchAgent agent, JobMode jobMode, long initialDelay, TimeUnit initialDelayTimeUnit,
			long delay, TimeUnit delayTimeUnit) {
		super(agent, ClearTempPathJob.class.getSimpleName(), ClearTempPathJob.class.getSimpleName(), jobMode);
		setDelay(initialDelay, initialDelayTimeUnit, delay, delayTimeUnit);
	}

	@Override
	protected void execute(PrivilegeContext ctx) throws Exception {
		RuntimeConfiguration runtimeConfiguration = getAgent().getStrolchConfiguration().getRuntimeConfiguration();
		File tempPath = runtimeConfiguration.getTempPath();
		if (!tempPath.exists()) {
			logger.info("Temp path {} does not exist, nothing to clear.", tempPath.getAbsolutePath());
			return;
		}

		boolean verbose = runtimeConfiguration.isVerbose();
		boolean deleteEnabled = runtimeConfiguration.isTempRetentionDeleteEnabled();
		if (deleteEnabled)
			logger.info("Clearing old data in temp path {}...", tempPath.getAbsolutePath());
		else
			logger.info("Simulating clearing of old data in temp path {}...", tempPath.getAbsolutePath());

		Stats stats = new Stats();

		File[] prefixes = tempPath.listFiles(File::isDirectory);
		if (prefixes != null) {
			for (File prefixDir : prefixes) {
				logger.info("Processing prefix {}...", prefixDir.getName());
				Duration retention = runtimeConfiguration.getTempRetention(prefixDir.getName());
				int keep = runtimeConfiguration.getTempRetentionKeep(prefixDir.getName());
				Stats prefixStats = new Stats();
				clearOldFiles(prefixDir, retention, keep, verbose, deleteEnabled, prefixStats);
				logStats(logger, prefixDir, prefixStats, deleteEnabled);
				stats.deletedFiles += prefixStats.deletedFiles;
				stats.deletedDirs += prefixStats.deletedDirs;
				stats.failedDeletions += prefixStats.failedDeletions;
				stats.deletedBytes += prefixStats.deletedBytes;
			}
		}

		// Also clear files directly in tempPath with default retention
		Duration defaultRetention = runtimeConfiguration.getTempRetention("default");
		int defaultKeep = runtimeConfiguration.getTempRetentionKeep("default");
		File[] rootFiles = tempPath.listFiles(File::isFile);
		if (rootFiles != null) {
			List<File> files = new ArrayList<>(Arrays.asList(rootFiles));
			if (files.size() > defaultKeep) {
				files.sort(Comparator.comparingLong(File::lastModified).reversed());
				for (int i = defaultKeep; i < files.size(); i++) {
					clearIfOld(files.get(i), defaultRetention, verbose, deleteEnabled, stats);
				}
			}
		}

		logStats(logger, tempPath, stats, deleteEnabled);
	}

	protected void logStats(Logger logger, File path, Stats stats, boolean deleteEnabled) {
		if (stats.deletedFiles > 0 || stats.deletedDirs > 0 || stats.failedDeletions > 0) {
			if (deleteEnabled) {
				logger.info(
						"Cleared {} files with a total size of {} and {} empty directories in temp path {}. ({} failed deletions)",
						stats.deletedFiles, FileHelper.humanizeFileSize(stats.deletedBytes), stats.deletedDirs,
						path.getAbsolutePath(), stats.failedDeletions);
			} else {
				logger.info(
						"Simulation: would have cleared {} files with a total size of {} and {} empty directories in temp path {}.",
						stats.deletedFiles, FileHelper.humanizeFileSize(stats.deletedBytes), stats.deletedDirs,
						path.getAbsolutePath());
			}
		} else {
			logger.info("No old data to clear in temp path {}.", path.getAbsolutePath());
		}
	}

	protected void clearOldFiles(File dir, Duration retention, int keep, boolean verbose, boolean deleteEnabled,
			Stats stats) {
		List<File> allFiles = new ArrayList<>();
		findFilesRecursive(dir, allFiles);

		if (allFiles.size() > keep) {
			allFiles.sort(Comparator.comparingLong(File::lastModified).reversed());

			for (int i = keep; i < allFiles.size(); i++) {
				clearIfOld(allFiles.get(i), retention, verbose, deleteEnabled, stats);
			}
		}

		// Cleanup empty directories
		cleanupEmptyDirectories(dir, verbose, deleteEnabled, stats);
	}

	protected void findFilesRecursive(File dir, List<File> allFiles) {
		File[] children = dir.listFiles();
		if (children == null)
			return;
		for (File child : children) {
			if (child.isDirectory())
				findFilesRecursive(child, allFiles);
			else
				allFiles.add(child);
		}
	}

	protected void cleanupEmptyDirectories(File dir, boolean verbose, boolean deleteEnabled, Stats stats) {
		File[] children = dir.listFiles();
		if (children == null)
			return;
		for (File child : children) {
			if (child.isDirectory()) {
				cleanupEmptyDirectories(child, verbose, deleteEnabled, stats);
				deleteIfEmpty(child, verbose, deleteEnabled, stats);
			}
		}
	}

	protected void clearIfOld(File file, Duration retention, boolean verbose, boolean deleteEnabled, Stats stats) {
		Instant lastModified = Instant.ofEpochMilli(file.lastModified());
		Instant threshold = Instant.now().minus(retention);
		if (lastModified.isBefore(threshold)) {
			long fileSize = file.length();
			if (deleteEnabled) {
				if (file.delete()) {
					stats.deletedFiles++;
					stats.deletedBytes += fileSize;
					if (verbose)
						logger.info("Deleted old temp file {}", file.getAbsolutePath());
				} else {
					stats.failedDeletions++;
					logger.warn("Failed to delete old temp file {}", file.getAbsolutePath());
				}
			} else {
				stats.deletedFiles++;
				stats.deletedBytes += fileSize;
			}
		}
	}

	protected void deleteIfEmpty(File dir, boolean verbose, boolean deleteEnabled, Stats stats) {
		File[] listFiles = dir.listFiles();
		if (listFiles != null && listFiles.length == 0) {
			if (deleteEnabled) {
				if (dir.delete()) {
					stats.deletedDirs++;
					if (verbose)
						logger.info("Deleted empty temp directory {}", dir.getAbsolutePath());
				}
			} else {
				stats.deletedDirs++;
			}
		}
	}

	protected static class Stats {
		public int deletedFiles;
		public int deletedDirs;
		public int failedDeletions;
		public long deletedBytes;
	}
}
