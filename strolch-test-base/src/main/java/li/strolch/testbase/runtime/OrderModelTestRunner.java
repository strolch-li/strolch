/*
 * Copyright (c) 2015-2025 Robert von Burg <eitch@eitchnet.ch>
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

import li.strolch.agent.api.OrderMap;
import li.strolch.agent.impl.DataStoreMode;
import li.strolch.model.Order;
import li.strolch.model.StrolchElement;
import li.strolch.model.parameter.StringParameter;
import li.strolch.persistence.api.OrderDao;
import li.strolch.persistence.api.PersistenceHandler;
import li.strolch.persistence.api.StrolchTransaction;
import li.strolch.privilege.model.Certificate;
import li.strolch.runtime.privilege.PrivilegeHandler;
import li.strolch.utils.collections.DateRange;

import java.time.LocalDate;
import java.util.*;

import static li.strolch.model.ModelGenerator.*;
import static org.junit.jupiter.api.Assertions.*;

@SuppressWarnings("nls")
public class OrderModelTestRunner {

	private static final String ID = "@testOrder";
	private static final String NAME = "Test Order";
	private static final String TYPE = "ToStock";

	private final RuntimeMock runtimeMock;
	private final String realmName;
	private final Certificate certificate;

	public OrderModelTestRunner(RuntimeMock runtimeMock, String realmName) {
		this.runtimeMock = runtimeMock;
		this.realmName = realmName;

		PrivilegeHandler privilegeHandler = runtimeMock.getContainer().getPrivilegeHandler();
		this.certificate = privilegeHandler.authenticate("test", "test".toCharArray());
	}

	public void runCreateOrderTest() {

		// create
		Order newOrder = createOrder("MyTestOrder", "Test Name", "TestType");
		try (StrolchTransaction tx = this.runtimeMock
				.getRealm(this.realmName)
				.openTx(this.certificate, "test", false)) {
			tx.add(newOrder);
			tx.commitOnClose();
		}
	}

	public void runQuerySizeTest() {

		// remove all
		try (StrolchTransaction tx = this.runtimeMock
				.getRealm(this.realmName)
				.openTx(this.certificate, "test", false)) {
			tx.getOrderMap().removeAll(tx, tx.getOrderMap().getAllElements(tx));
			tx.commitOnClose();
		}
		try (StrolchTransaction tx = this.runtimeMock.getRealm(this.realmName).openTx(this.certificate, "test", true)) {
			long size = tx.getOrderMap().querySize(tx);
			assertEquals(0, size, "Should have 0 objects");
		}

		// create three orders
		Order order1 = createOrder("myTestOrder1", "Test Name", "QTestType1");
		Order order2 = createOrder("myTestOrder2", "Test Name", "QTestType2");
		Order order3 = createOrder("myTestOrder3", "Test Name", "QTestType3");

		order1.setDate(LocalDate.of(2018, 3, 1));
		order2.setDate(LocalDate.of(2019, 4, 1));
		order3.setDate(LocalDate.of(2019, 5, 1));

		try (StrolchTransaction tx = this.runtimeMock
				.getRealm(this.realmName)
				.openTx(this.certificate, "test", false)) {
			tx.add(order1);
			tx.add(order2);
			tx.add(order3);
			tx.commitOnClose();
		}

		// query size
		try (StrolchTransaction tx = this.runtimeMock.getRealm(this.realmName).openTx(this.certificate, "test", true)) {
			long size = tx.getOrderMap().querySize(tx);
			assertEquals(3, size, "Should have three objects");

			size = tx.getOrderMap().querySize(tx, "QTestType1");
			assertEquals(1, size, "Should have only one object of type 'QTestType1'");

			size = tx.getOrderMap().querySize(tx, "QTestType2");
			assertEquals(1, size, "Should have only one object of type 'QTestType1'");

			size = tx.getOrderMap().querySize(tx, "QTestType3");
			assertEquals(1, size, "Should have only one object of type 'QTestType1'");

			size = tx.getOrderMap().querySize(tx, "NonExistingType");
			assertEquals(0, size, "Should have zero objects of type 'NonExistingType'");

			assertEquals(1L, tx.getOrderMap().querySize(tx, order1));
			assertEquals(1L, tx.getOrderMap().querySize(tx, order2));
			assertEquals(1L, tx.getOrderMap().querySize(tx, order3));

			assertEquals(1L, tx.getOrderMap().querySize(tx, order1.getType(), order1.getId()));
			assertEquals(1L, tx.getOrderMap().querySize(tx, order2.getType(), order2.getId()));
			assertEquals(1L, tx.getOrderMap().querySize(tx, order3.getType(), order3.getId()));

			assertEquals(0L, tx.getOrderMap().querySize(tx, "NonExistingType", "non-existing"));
		}

		try (StrolchTransaction tx = this.runtimeMock.getRealm(this.realmName).openTx(this.certificate, "test", true)) {
			PersistenceHandler persistenceHandler = this.runtimeMock.getComponent(PersistenceHandler.class);
			OrderDao dao = persistenceHandler.getOrderDao(tx);

			LocalDate _2017 = LocalDate.of(2017, 1, 1);
			LocalDate _2018 = LocalDate.of(2018, 1, 1);
			LocalDate _20180301 = LocalDate.of(2018, 3, 1);
			LocalDate _20190401 = LocalDate.of(2019, 4, 1);
			LocalDate _20190501 = LocalDate.of(2019, 5, 1);
			LocalDate _2020 = LocalDate.of(2020, 1, 1);

			long size;

			size = dao.querySize(new DateRange().to(_2017, true));
			assertEquals(0, size, "Expect 0 Orders before 2017 inc");

			size = dao.querySize(new DateRange().from(_2017, true).to(_2018, true));
			assertEquals(0, size, "Expect 0 Orders between _2017 inc and _2018 inc");

			size = dao.querySize(new DateRange().from(_2018, true).to(_20180301, false));
			assertEquals(0, size, "Expect 0 Orders between _2018 inc and _20180301 exc");

			size = dao.querySize(new DateRange().from(_2018, true).to(_20180301, true));
			assertEquals(1, size, "Expect 1 Orders between 2018 inc and _20180301 inc");

			size = dao.querySize(new DateRange().from(_20180301, false).to(_20190401, false));
			assertEquals(0, size, "Expect 0 Orders between _20180301 exc and _20190401 exc");

			size = dao.querySize(new DateRange().from(_2017, true));
			assertEquals(3, size, "Expect 3 Orders from _2017 inc");

			size = dao.querySize(new DateRange().from(_2020, true));
			assertEquals(0, size, "Expect 0 Orders from _2020 inc");

			size = dao.querySize(new DateRange().from(_20190501, true).to(_2020, true));
			assertEquals(1, size, "Expect 1 Orders from _20190501 inc to _2020 inc");

			DateRange dateRange = new DateRange().from(_2017, true).to(_20190401, true);
			String[] types = {"QTestType1", "QTestType2", "QTestType3"};

			size = dao.querySize(dateRange, types);
			assertEquals(2, size, "Expect 2 Orders from _2017 inc to _20190401 inc by types");

			List<Order> orders;

			orders = dao.queryAll(dateRange);
			assertEquals(2, orders.size(), "Expect 2 Orders from _2017 inc to _20190401 inc");

			if (dao.supportsPaging()) {
				orders = dao.queryAll(dateRange, 2, 1, true);
				assertEquals(1, orders.size(), "Expect 1 Orders from _2017 inc to _20190401 inc offset 1 limit 2");
				assertEquals("myTestOrder2", orders.get(0).getId(), "Expect order myTestOrder2");

				orders = dao.queryAll(new DateRange().from(_2017, true).to(_2020, true), 2, 1, true);
				assertEquals(2, orders.size(), "Expect 2 Orders from _2017 inc to _2020 inc offset 1 limit 2");
				assertEquals("myTestOrder2", orders.get(0).getId(), "Expect order myTestOrder2");
				assertEquals("myTestOrder3", orders.get(1).getId(), "Expect order myTestOrder3");
			}
		}
	}

	public void runCrudTests() {

		// create
		Order newOrder = createOrder(ID, NAME, TYPE);
		try (StrolchTransaction tx = this.runtimeMock
				.getRealm(this.realmName)
				.openTx(this.certificate, "test", false)) {
			tx.add(newOrder);
			tx.commitOnClose();
		}

		// read
		Order readOrder;
		try (StrolchTransaction tx = this.runtimeMock
				.getRealm(this.realmName)
				.openTx(this.certificate, "test", false)) {
			readOrder = tx.getOrderBy(TYPE, ID);
		}
		assertNotNull(readOrder, "Should read Order with id " + ID);

		// update
		StringParameter sParam = readOrder.getParameter(BAG_ID, PARAM_STRING_ID);
		String newStringValue = "Giddiya!";
		sParam.setValue(newStringValue);
		try (StrolchTransaction tx = this.runtimeMock
				.getRealm(this.realmName)
				.openTx(this.certificate, "test", false)) {
			tx.update(readOrder);
			tx.commitOnClose();
		}

		// read updated
		Order updatedOrder;
		try (StrolchTransaction tx = this.runtimeMock.getRealm(this.realmName).openTx(this.certificate, "test", true)) {
			updatedOrder = tx.getOrderBy(TYPE, ID);
		}
		assertNotNull(updatedOrder, "Should read Order with id " + ID);
		if (this.runtimeMock.getRealm(this.realmName).getMode() != DataStoreMode.CACHED)
			assertNotSame(readOrder, updatedOrder, "Objects can't be the same reference after re-reading!");
		StringParameter updatedParam = readOrder.getParameter(BAG_ID, PARAM_STRING_ID);
		assertEquals(newStringValue, updatedParam.getValue());

		// delete
		try (StrolchTransaction tx = this.runtimeMock
				.getRealm(this.realmName)
				.openTx(this.certificate, "test", false)) {
			tx.remove(readOrder);
			tx.commitOnClose();
		}

		// fail to re-read
		try (StrolchTransaction tx = this.runtimeMock.getRealm(this.realmName).openTx(this.certificate, "test", true)) {
			Order order = tx.getOrderBy(TYPE, ID);
			assertNull(order, "Should not read Order with id " + ID);
		}

		// create with same ID, but different types
		try (StrolchTransaction tx = this.runtimeMock
				.getRealm(this.realmName)
				.openTx(this.certificate, "test", false)) {
			Order order = createOrder("non-unique-id", "NonUnique1", "NonUnique1");
			tx.add(order);
			tx.commitOnClose();
		}
		try (StrolchTransaction tx = this.runtimeMock
				.getRealm(this.realmName)
				.openTx(this.certificate, "test", false)) {
			Order order = createOrder("non-unique-id", "NonUnique2", "NonUnique2");
			tx.add(order);
			tx.commitOnClose();
		}

		// update elements
		try (StrolchTransaction tx = this.runtimeMock
				.getRealm(this.realmName)
				.openTx(this.certificate, "test", false)) {
			Order order1 = tx.getOrderBy("NonUnique1", "non-unique-id");
			Order order2 = tx.getOrderBy("NonUnique2", "non-unique-id");
			assertNotNull(order1);
			assertNotNull(order2);
			assertEquals("NonUnique1", order1.getName());
			assertEquals("NonUnique2", order2.getName());

			order1.setName("New Name 1!");
			order2.setName("New Name 2!");
			tx.update(order1);
			tx.update(order2);
			tx.commitOnClose();
		}

		// remove elements
		try (StrolchTransaction tx = this.runtimeMock
				.getRealm(this.realmName)
				.openTx(this.certificate, "test", false)) {
			Order order1 = tx.getOrderBy("NonUnique1", "non-unique-id");
			Order order2 = tx.getOrderBy("NonUnique2", "non-unique-id");
			assertNotNull(order1);
			assertNotNull(order2);
			assertEquals("New Name 1!", order1.getName());
			assertEquals("New Name 2!", order2.getName());

			tx.remove(order1);
			tx.remove(order2);
			tx.commitOnClose();
		}

		// validate doesn't exist anymore
		try (StrolchTransaction tx = this.runtimeMock
				.getRealm(this.realmName)
				.openTx(this.certificate, "test", false)) {
			Order order1 = tx.getOrderBy("NonUnique1", "non-unique-id");
			Order order2 = tx.getOrderBy("NonUnique2", "non-unique-id");
			assertNull(order1);
			assertNull(order2);
		}
	}

	public void runBulkOperationTests() {

		// create 15 orders
		List<Order> orders = new ArrayList<>();
		orders.addAll(createOrders(0, 5, "@", "My Order", "MyType1"));
		orders.addAll(createOrders(orders.size(), 5, "@", "Other Order", "MyType2"));
		orders.addAll(createOrders(orders.size(), 5, "@", "Further Order", "MyType3"));

		// sort them so we know which order our objects are
		orders.sort(Comparator.comparing(StrolchElement::getId));

		// first clear the map, so that we have a clean state
		try (StrolchTransaction tx = this.runtimeMock
				.getRealm(this.realmName)
				.openTx(this.certificate, "test", false)) {
			OrderMap orderMap = tx.getOrderMap();
			List<Order> allElements = orderMap.getAllElements(tx);
			long removed = orderMap.removeAll(tx);
			assertEquals(allElements.size(), removed);
			assertEquals(0, orderMap.querySize(tx));
			tx.commitOnClose();
		}

		{
			// make sure it is empty
			try (StrolchTransaction tx = this.runtimeMock
					.getRealm(this.realmName)
					.openTx(this.certificate, "test", true)) {
				OrderMap orderMap = tx.getOrderMap();
				assertEquals(0, orderMap.querySize(tx));
			}

			// now add some orders
			try (StrolchTransaction tx = this.runtimeMock
					.getRealm(this.realmName)
					.openTx(this.certificate, "test", false)) {
				tx.getOrderMap().addAll(tx, orders);
				tx.commitOnClose();
			}

			// make sure we have our expected size
			try (StrolchTransaction tx = this.runtimeMock
					.getRealm(this.realmName)
					.openTx(this.certificate, "test", true)) {
				OrderMap orderMap = tx.getOrderMap();
				assertEquals(orders.size(), orderMap.querySize(tx));
				assertEquals(5, orderMap.querySize(tx, "MyType3"));
			}

			// now use the remove all by type
			try (StrolchTransaction tx = this.runtimeMock
					.getRealm(this.realmName)
					.openTx(this.certificate, "test", false)) {
				tx.getOrderMap().removeAllBy(tx, "MyType3");
				tx.commitOnClose();
			}

			// again make sure we have our expected size
			try (StrolchTransaction tx = this.runtimeMock
					.getRealm(this.realmName)
					.openTx(this.certificate, "test", true)) {
				OrderMap orderMap = tx.getOrderMap();
				assertEquals(orders.size() - 5, orderMap.querySize(tx));
				assertEquals(0, orderMap.querySize(tx, "MyType3"));
			}

			// now use the remove all
			try (StrolchTransaction tx = this.runtimeMock
					.getRealm(this.realmName)
					.openTx(this.certificate, "test", false)) {
				long removed = tx.getOrderMap().removeAll(tx);
				assertEquals(orders.size() - 5, removed);
				tx.commitOnClose();
			}

			// again make sure we have our expected size
			try (StrolchTransaction tx = this.runtimeMock
					.getRealm(this.realmName)
					.openTx(this.certificate, "test", true)) {
				OrderMap orderMap = tx.getOrderMap();
				assertEquals(0, orderMap.querySize(tx));
			}
		}

		// remove the version
		orders.forEach(t -> t.setVersion(null));

		// now add all again
		try (StrolchTransaction tx = this.runtimeMock
				.getRealm(this.realmName)
				.openTx(this.certificate, "test", false)) {
			tx.getOrderMap().addAll(tx, orders);
			tx.commitOnClose();
		}

		Set<String> expectedTypes = new HashSet<>();
		expectedTypes.add("MyType1");
		expectedTypes.add("MyType2");
		expectedTypes.add("MyType3");

		try (StrolchTransaction tx = this.runtimeMock.getRealm(this.realmName).openTx(this.certificate, "test", true)) {
			List<Order> allOrders = tx.getOrderMap().getAllElements(tx);
			allOrders.sort(Comparator.comparing(StrolchElement::getId));
			assertEquals(orders, allOrders);
		}

		try (StrolchTransaction tx = this.runtimeMock.getRealm(this.realmName).openTx(this.certificate, "test", true)) {
			OrderMap orderMap = tx.getOrderMap();

			Set<String> types = orderMap.getTypes(tx);
			assertEquals(expectedTypes, types);

			Set<String> keySet = orderMap.getAllKeys(tx);
			assertEquals(15, keySet.size());

			for (String type : types) {
				Set<String> idsByType = orderMap.getKeysBy(tx, type);
				assertEquals(5, idsByType.size());

				List<Order> ordersByType = orderMap.getElementsBy(tx, type);
				assertEquals(5, ordersByType.size());
			}
		}

		try (StrolchTransaction tx = this.runtimeMock.getRealm(this.realmName).openTx(this.certificate, "test", true)) {
			Order order = tx.getOrderBy("MyType1", "@00000001");
			assertNotNull(order);
			order = tx.getOrderBy("MyType2", "@00000006");
			assertNotNull(order);
			order = tx.getOrderBy("MyType3", "@00000011");
			assertNotNull(order);
		}
	}
}
