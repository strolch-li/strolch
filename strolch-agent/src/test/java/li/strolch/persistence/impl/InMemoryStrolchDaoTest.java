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

package li.strolch.persistence.impl;

import li.strolch.model.Order;
import li.strolch.model.Resource;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

public class InMemoryStrolchDaoTest {

	private static final int WRITER_COUNT = 8;
	private static final int ORDERS_PER_WRITER = 1_000;
	private static final int ORDER_COUNT = WRITER_COUNT * ORDERS_PER_WRITER;

	private final InMemoryStrolchDao<Order> dao = new InMemoryStrolchDao<>();

	@BeforeEach
	@AfterEach
	public void clearOrderDao() throws Exception {
		new InMemoryOrderDao().removeAll();
	}

	@Test
	public void shouldHaveElementByElement() {
		InMemoryStrolchDao<Resource> resourceDao = new InMemoryStrolchDao<>();
		Resource existing = new Resource("resource1", "Resource 1", "MyType");
		Resource missing = new Resource("resource2", "Resource 2", "MyType");

		resourceDao.save(existing);

		assertTrue(resourceDao.hasElement(existing));
		assertFalse(resourceDao.hasElement(missing));
	}

	@Test
	public void shouldHaveElementByTypeAndId() {
		InMemoryStrolchDao<Resource> resourceDao = new InMemoryStrolchDao<>();
		Resource existing = new Resource("resource1", "Resource 1", "MyType");

		resourceDao.save(existing);

		assertTrue(resourceDao.hasElement("MyType", "resource1"));
		assertFalse(resourceDao.hasElement("MyType", "resource2"));
		assertFalse(resourceDao.hasElement("OtherType", "resource1"));
	}

	@Test
	public void shouldRetainConcurrentWritesForSameAndDifferentTypes() throws Exception {
		List<ThrowingRunnable> writes = new ArrayList<>();
		List<InMemoryOrderDao> orderDaos = new ArrayList<>();
		for (int writer = 0; writer < WRITER_COUNT; writer++)
			orderDaos.add(new InMemoryOrderDao());

		for (int writer = 0; writer < WRITER_COUNT; writer++) {
			int writerId = writer;
			InMemoryOrderDao orderDao = orderDaos.get(writer);
			writes.add(() -> {
				for (int i = 0; i < ORDERS_PER_WRITER; i++) {
					orderDao.save(order(writerId + "-" + i, "Type" + (writerId % 3)));
				}
			});
		}

		runConcurrently(writes);

		InMemoryOrderDao orderDao = new InMemoryOrderDao();
		assertEquals(ORDER_COUNT, orderDao.querySize());
		assertEquals(ORDER_COUNT, orderDao.queryAll("Type0", "Type1", "Type2").size());
	}

	@Test
	public void shouldSupportConcurrentReadsAndRemovals() throws Exception {
		List<Order> orders = new ArrayList<>();
		for (int i = 0; i < ORDER_COUNT; i++) {
			Order order = order("order-" + i, "Type" + (i % 3));
			orders.add(order);
			dao.save(order);
		}

		List<ThrowingRunnable> operations = new ArrayList<>();
		for (int reader = 0; reader < 3; reader++) {
			operations.add(() -> {
				for (int i = 0; i < 500; i++) {
					dao.queryAll();
					dao.queryTypes();
					dao.querySize();
					dao.queryBy("Type0", "order-0", 0);
				}
			});
		}
		for (int remover = 0; remover < 3; remover++) {
			int partition = remover;
			operations.add(() -> {
				for (int i = partition; i < orders.size(); i += 3)
					dao.remove(orders.get(i));
			});
		}

		runConcurrently(operations);

		assertEquals(0, dao.querySize());
	}

	@Test
	public void shouldReturnDetachedCollections() throws Exception {
		Order order = order("order-1", "Type1");
		dao.save(order);

		dao.getElements().addElement("Type2", order("order-2", "Type2"));
		dao.getElements().getList("Type1").clear();
		dao.queryTypes().clear();

		assertEquals(1, dao.querySize());
		assertEquals(order, dao.queryBy("Type1", "order-1", 0));
		assertFalse(dao.queryTypes().isEmpty());
		assertTrue(dao.getElements().getList("Type1").contains(order));
	}

	@Test
	public void shouldShareOrderStoreAcrossDaoInstances() throws Exception {
		InMemoryOrderDao firstDao = new InMemoryOrderDao();
		InMemoryOrderDao secondDao = new InMemoryOrderDao();
		Order order = order("order-1", "Type1");

		firstDao.save(order);

		assertEquals(1, secondDao.querySize());
		assertEquals(order, secondDao.queryBy("Type1", "order-1", 0));
	}

	private static Order order(String id, String type) {
		return new Order(id, id, type);
	}

	private static void runConcurrently(List<ThrowingRunnable> operations) throws Exception {
		ExecutorService executor = Executors.newFixedThreadPool(operations.size());
		CountDownLatch start = new CountDownLatch(1);
		try {
			List<Future<?>> futures = new ArrayList<>();
			for (ThrowingRunnable operation : operations) {
				futures.add(executor.submit(() -> {
					start.await();
					operation.run();
					return null;
				}));
			}
			start.countDown();
			for (Future<?> future : futures)
				future.get();
		} finally {
			executor.shutdownNow();
		}
	}

	@FunctionalInterface
	private interface ThrowingRunnable {
		void run() throws Exception;
	}
}