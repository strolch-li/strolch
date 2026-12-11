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
import li.strolch.agent.api.Observer;
import li.strolch.agent.api.StrolchRealm;
import li.strolch.model.Resource;
import li.strolch.model.StrolchRootElement;
import li.strolch.model.Tags;
import li.strolch.persistence.api.StrolchTransaction;
import li.strolch.privilege.model.Certificate;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.security.SecureRandom;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;

public class ObserverHandlerTests {

	public static final Logger logger = LoggerFactory.getLogger(ObserverHandlerTests.class);

	private static final String TARGET_PATH = "target/" + ObserverHandlerTests.class.getSimpleName();
	private static final String SOURCE_PATH = "src/test/resources/transienttest";
	public static final int MAX_WAIT_PER_UPDATE = 100;
	public static final int UPDATE_SIZE = 50;

	private static RuntimeMock runtimeMock;
	private static Certificate cert;

	private static final AtomicInteger updateCount = new AtomicInteger(0);

	@BeforeAll
	public static void beforeClass() {
		runtimeMock = new RuntimeMock(TARGET_PATH, SOURCE_PATH).mockRuntime();
		runtimeMock.startContainer();
		cert = runtimeMock.getPrivilegeHandler().authenticate("test", "test".toCharArray());

		// register an observer
		StrolchRealm realm = runtimeMock.getAgent().getContainer().getRealm(cert);
		realm.getObserverHandler().registerObserver(Tags.RESOURCE, new TestObserver());
	}

	@AfterAll
	public static void afterClass() {
		if (cert != null)
			runtimeMock.getPrivilegeHandler().invalidate(cert);
		if (runtimeMock != null)
			runtimeMock.destroyRuntime();
	}

	@Test
	public void shouldNotifyObservers() throws InterruptedException {

		updateCount.set(0);
		long expectedCount = 0;

		for (int i = 0; i < UPDATE_SIZE; i++) {
			StrolchRealm realm = runtimeMock.getAgent().getContainer().getRealm(cert);
			try (StrolchTransaction tx = realm.openTx(cert, ParallelTests.class, false)) {
				tx.add(new Resource("res_" + i, "Resource " + i, "MyType"));
				tx.commitOnClose();
			}

			expectedCount++;
		}

		long start = System.currentTimeMillis();
		long maxWaitTime = MAX_WAIT_PER_UPDATE * expectedCount;
		while (updateCount.get() != expectedCount) {
			Thread.sleep(50L);
			if ((System.currentTimeMillis() - start) > maxWaitTime)
				throw new IllegalStateException("Updates didn't complete in " + maxWaitTime + "ms");
		}

		assertEquals(UPDATE_SIZE, updateCount.get(), "Expected " + UPDATE_SIZE + " updates!");
	}

	static class TestObserver implements Observer {
		private final SecureRandom random = new SecureRandom();

		@Override
		public void add(String key, List<StrolchRootElement> elements) throws Exception {
			int wait = random.nextInt(MAX_WAIT_PER_UPDATE);
			Thread.sleep(wait);
			for (StrolchRootElement element : elements) {
				logger.info("Added {} {} took {}ms", key, element.getLocator(), wait);
			}

			updateCount.incrementAndGet();
		}
	}
}
