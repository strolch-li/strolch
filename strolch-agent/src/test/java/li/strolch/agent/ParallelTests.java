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

package li.strolch.agent;

import li.strolch.RuntimeMock;
import li.strolch.agent.api.StrolchAgent;
import li.strolch.agent.api.StrolchRealm;
import li.strolch.model.ModelGenerator;
import li.strolch.model.StrolchElement;
import li.strolch.persistence.api.StrolchTransaction;
import li.strolch.privilege.model.Certificate;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.ForkJoinPool;
import java.util.concurrent.ForkJoinTask;

import static java.util.stream.Collectors.toList;

public class ParallelTests {

	public static final Logger logger = LoggerFactory.getLogger(ParallelTests.class);

	private static final String TARGET_PATH = "target/" + ParallelTests.class.getSimpleName();
	private static final String SOURCE_PATH = "src/test/resources/transienttest";

	private static RuntimeMock runtimeMock;
	private static Certificate cert;

	@BeforeAll
	public static void beforeClass() {
		runtimeMock = new RuntimeMock(TARGET_PATH, SOURCE_PATH).mockRuntime();
		runtimeMock.startContainer();
		cert = runtimeMock.getPrivilegeHandler().authenticate("test", "test".toCharArray());

		// generate a some elements
		StrolchRealm realm = runtimeMock.getAgent().getContainer().getRealm(cert);
		try (StrolchTransaction tx = realm.openTx(cert, ParallelTests.class, false)) {

			for (int i = 0; i < 500; i++) {
				String id = StrolchAgent.getUniqueId();
				tx.add(ModelGenerator.createResource(id, id, "SomeType"));
			}

			tx.commitOnClose();
		}
	}

	@AfterAll
	public static void afterClass() {
		if (cert != null)
			runtimeMock.getPrivilegeHandler().invalidate(cert);
		if (runtimeMock != null)
			runtimeMock.destroyRuntime();
	}

	@Test
	public void shouldAccessElementMapsInParallel() {

		ForkJoinPool forkJoinPool = ForkJoinPool.commonPool();

		List<ParallelTask> tasks = new ArrayList<>();
		for (int i = 0; i < 5; i++) {
			ParallelTask task = new ParallelTask();
			tasks.add(task);
			forkJoinPool.execute(task);
		}

		for (ParallelTask task : tasks) {
			task.join();
		}
	}

	public static class ParallelTask extends ForkJoinTask<Void> {

		@Override
		public Void getRawResult() {
			return null;
		}

		@Override
		protected void setRawResult(Void value) {
			//
		}

		@Override
		protected boolean exec() {

			long start = System.currentTimeMillis();

			while (System.currentTimeMillis() - start < 100L) {

				StrolchRealm realm = runtimeMock.getAgent().getContainer().getRealm(cert);
				try (StrolchTransaction tx = realm.openTx(cert, ParallelTests.class, false)) {

					List<String> ids = tx.streamResources().map(StrolchElement::getId).collect(toList());
					logger.info("There are {} Resources!", ids.size());

					ids = tx.streamResources("SomeType", "TestType").map(StrolchElement::getId).collect(toList());
					logger.info("There are {} Resources of type SomeType", ids.size());
				}
			}

			return true;
		}
	}
}
