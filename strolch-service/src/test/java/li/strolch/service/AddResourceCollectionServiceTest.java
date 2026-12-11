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

import li.strolch.model.ModelGenerator;
import li.strolch.model.StrolchRootElement;
import li.strolch.service.api.Service;
import li.strolch.service.api.ServiceResult;
import li.strolch.service.test.AbstractRealmServiceTest;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;

/**
 * @author Robert von Burg <eitch@eitchnet.ch>
 */
public class AddResourceCollectionServiceTest
		extends AbstractRealmServiceTest<StrolchRootElementListArgument, ServiceResult> {

	@Test
	public void runTest() {

		runServiceInAllRealmTypes();
	}

	@Override
	protected Class<? extends Service<StrolchRootElementListArgument, ServiceResult>> getSvcClass() {
		return AddResourcesService.class;
	}

	@Override
	protected StrolchRootElementListArgument getArgInstance() {

		StrolchRootElementListArgument arg = new StrolchRootElementListArgument();

		ArrayList<StrolchRootElement> resources = new ArrayList<>();
		resources.add(ModelGenerator.createResource("firstRes", "First Resource", "AdditionalResources"));
		resources.add(ModelGenerator.createResource("secondRes", "Second Resource", "AdditionalResources"));
		resources.add(ModelGenerator.createResource("thirdRes", "Third Resource", "AdditionalResources"));

		arg.rootElements = resources;

		return arg;
	}
}
