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
package li.strolch.privilege.handler;

import li.strolch.privilege.base.PrivilegeException;
import li.strolch.utils.ThrowingConsumer;

import java.io.File;
import java.io.IOException;
import java.nio.channels.FileChannel;
import java.nio.channels.FileLock;
import java.nio.channels.OverlappingFileLockException;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.util.Collection;
import java.util.Comparator;
import java.util.TreeSet;
import java.util.function.Consumer;

final class XmlPersistenceSupport {

	record StoreLock(FileChannel channel, FileLock lock) {
	}

	@FunctionalInterface
	interface LockChannelFactory {
		FileChannel open(Path lockPath) throws IOException;
	}

	@FunctionalInterface
	interface TemporaryFileFactory {
		Path create(Path parent, Path target) throws IOException;
	}

	private XmlPersistenceSupport() {
	}

	static void acquireLocks(Collection<Path> lockPaths, LockChannelFactory channelFactory,
			Consumer<StoreLock> acquired, String processConflict, String handlerConflict, String ioFailure) {
		try {
			var sortedPaths = new TreeSet<>(Comparator.comparing(Path::toString));
			sortedPaths.addAll(lockPaths);
			for (Path lockPath : sortedPaths) {
				FileChannel channel = channelFactory.open(lockPath);
				try {
					FileLock lock = channel.tryLock();
					if (lock == null)
						throw new PrivilegeException(processConflict);
					acquired.accept(new StoreLock(channel, lock));
					channel = null;
				} finally {
					if (channel != null)
						channel.close();
				}
			}
		} catch (OverlappingFileLockException e) {
			throw new PrivilegeException(handlerConflict, e);
		} catch (IOException e) {
			throw new PrivilegeException(ioFailure, e);
		}
	}

	static void writeDurably(File targetFile, ThrowingConsumer<File> writer, TemporaryFileFactory temporaryFileFactory,
			String atomicMoveFailure) throws Exception {
		Path target = targetFile.getCanonicalFile().toPath();
		Path parent = target.getParent();
		if (parent == null)
			throw new IOException("Persistence target has no parent directory: " + target);
		Files.createDirectories(parent);
		Path temporary = temporaryFileFactory.create(parent, target);
		try {
			writer.accept(temporary.toFile());
			forceFile(temporary);
			Files.move(temporary, target, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING);
			forceDirectory(parent);
		} catch (AtomicMoveNotSupportedException e) {
			IOException failure = new IOException(atomicMoveFailure, e);
			deleteTemporaryFile(temporary, failure);
			throw failure;
		} catch (Exception e) {
			deleteTemporaryFile(temporary, e);
			throw e;
		}
	}

	static void forceFile(Path file) throws IOException {
		try (FileChannel fileChannel = FileChannel.open(file, StandardOpenOption.WRITE)) {
			fileChannel.force(true);
		}
	}

	static void forceDirectory(Path directory) throws IOException {
		if (directory == null)
			return;
		try (FileChannel directoryChannel = FileChannel.open(directory, StandardOpenOption.READ)) {
			directoryChannel.force(true);
		}
	}

	private static void deleteTemporaryFile(Path temporary, Exception failure) {
		try {
			Files.deleteIfExists(temporary);
		} catch (IOException e) {
			failure.addSuppressed(e);
		}
	}
}