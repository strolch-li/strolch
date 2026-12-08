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
package li.strolch.service;

import li.strolch.persistence.api.StrolchTransaction;
import li.strolch.service.api.Service;
import li.strolch.service.api.ServiceResult;
import li.strolch.service.test.AbstractRealmServiceTest;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;

/**
 * @author Robert von Burg <eitch@eitchnet.ch>
 */
public class ClearModelServiceTest extends AbstractRealmServiceTest<ClearModelArgument, ServiceResult> {

	private ClearModelArgument arg;

	@Test
	public void runClearTest() {

		Runner validator = (strolchRealm, container) -> {
			try (StrolchTransaction tx = strolchRealm.openTx(ClearModelServiceTest.this.certificate, "test", true)) {
				assertEquals(0, tx.getResourceMap().querySize(tx));
				assertEquals(0, tx.getOrderMap().querySize(tx));
			}
		};

		this.arg = new ClearModelArgument();
		this.arg.clearOrders = true;
		this.arg.clearResources = true;

		runServiceInAllRealmTypes(null, validator, null);
	}

	@Test
	public void runClearOnlyOrdersTest() {

		Runner validator = (strolchRealm, container) -> {
			try (StrolchTransaction tx = strolchRealm.openTx(ClearModelServiceTest.this.certificate, "test", true)) {
				assertNotEquals(0, tx.getResourceMap().querySize(tx));
				assertEquals(0, tx.getOrderMap().querySize(tx));
			}
		};

		this.arg = new ClearModelArgument();
		this.arg.clearOrders = true;
		this.arg.clearResources = false;

		runServiceInAllRealmTypes(null, validator, null);
	}

	@Test
	public void runClearOnlyResourcesTest() {

		Runner validator = (strolchRealm, container) -> {
			try (StrolchTransaction tx = strolchRealm.openTx(ClearModelServiceTest.this.certificate, "test", true)) {
				assertNotEquals(0, tx.getOrderMap().querySize(tx));
				assertEquals(0, tx.getResourceMap().querySize(tx));
			}
		};

		this.arg = new ClearModelArgument();
		this.arg.clearOrders = false;
		this.arg.clearResources = true;

		runServiceInAllRealmTypes(null, validator, null);
	}

	@Override
	protected Class<? extends Service<ClearModelArgument, ServiceResult>> getSvcClass() {
		return ClearModelService.class;
	}

	@Override
	protected ClearModelArgument getArgInstance() {
		return this.arg;
	}
}
