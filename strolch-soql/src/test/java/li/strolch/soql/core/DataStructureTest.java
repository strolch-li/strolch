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

package li.strolch.soql.core;

import li.strolch.model.StrolchRootElement;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;

public class DataStructureTest extends BaseTest {

	Map<String, List<StrolchRootElement>> structure;

	@BeforeEach
	public void init() {
		structure = new LinkedHashMap<>();
		structure.put("r", getTestRessources(6));
		structure.put("o", getTestOrders(3));
		structure.put("a", getTestActivities(4));
		// System.out.println(structure);
	}

	@Test
	public void buildProduct() {

		// it's ugly indexing stuff, so here we go
		final String[] keys = structure.keySet().toArray(new String[0]); // the nicknames of the entities
		final int numberOfKeys = keys.length;

		// get an overview of how many elements we have to take into account
		final int[] numberOfEntities = new int[numberOfKeys];
		for (int keyIndex = 0; keyIndex < numberOfKeys; keyIndex++) {
			numberOfEntities[keyIndex] = structure.get(keys[keyIndex]).size();
		}

		// build cartesian product
		final List<List<StrolchRootElement>> cartesianProduct = new ArrayList<>();
		final IndexPointer indexPointer = new IndexPointer(numberOfEntities);
		while (indexPointer.hasNext()) {

			final List<StrolchRootElement> row = new ArrayList<>();
			cartesianProduct.add(row);

			int[] pointer = indexPointer.next();

			// fasten your seat belts, here we go
			for (int keyIndex = 0; keyIndex < numberOfKeys; keyIndex++) {
				final Object key = keys[keyIndex];
				final List<StrolchRootElement> elements = structure.get(key);
				final StrolchRootElement element = elements.get(pointer[keyIndex]);
				row.add(element);
			}
		}

		assertEquals(72, cartesianProduct.size());
	}
}
