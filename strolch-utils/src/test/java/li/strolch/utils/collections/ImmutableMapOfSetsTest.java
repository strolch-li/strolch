/*
 * Copyright (c) 2025 Robert von Burg <eitch@eitchnet.ch>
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

package li.strolch.utils.collections;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.Set;

import static org.junit.jupiter.api.Assertions.*;

public class ImmutableMapOfSetsTest {

	private MapOfSets<String, Integer> mapOfSets;

	@BeforeEach
	public void setUp() {
		MapOfSets<String, Integer> mapOfSets = new MapOfSets<>();
		mapOfSets.addSet("Key1", Set.of(1, 2, 3));
		mapOfSets.addSet("Key2", Set.of(4, 5, 6));
		this.mapOfSets = MapOfSets.copyOf(mapOfSets);
	}

	@Test
	public void testAddAllWhenImmutable_ShouldThrowException() {
		assertThrows(UnsupportedOperationException.class, () -> {
			MapOfSets<String, Integer> otherMap = new MapOfSets<>();
			otherMap.addSet("Key1", Set.of(1, 2, 3));
			this.mapOfSets.addAll(otherMap);
		});
	}

	@Test
	public void testAddElementWhenImmutable_ShouldThrowException() {
		assertThrows(UnsupportedOperationException.class, () -> this.mapOfSets.addElement("Key1", 1));
	}

	@Test
	public void testAddListWhenImmutable_ShouldThrowException() {
		assertThrows(UnsupportedOperationException.class, () -> this.mapOfSets.addSet("Key1", Set.of(1, 2, 3)));
	}

	@Test
	public void testRemoveElementWhenImmutable_ShouldThrowException() {
		assertThrows(UnsupportedOperationException.class, () -> this.mapOfSets.removeElement("Key1", 1));
	}

	@Test
	public void testRemoveListWhenImmutable_ShouldThrowException() {
		assertThrows(UnsupportedOperationException.class, () -> this.mapOfSets.removeSet("Key1"));
	}

	@Test
	public void testClearWhenImmutable_ShouldThrowException() {
		assertThrows(UnsupportedOperationException.class, () -> this.mapOfSets.clear());
	}

	@Test
	public void testComputeIfAbsentWhenImmutable_ShouldThrowException() {
		assertThrows(UnsupportedOperationException.class,
				() -> this.mapOfSets.computeIfAbsent("Key1", _ -> Set.of(1, 2, 3)));
	}

	@Test
	public void testGetSetThenAddWhenImmutable_ShouldThrowException() {
		assertThrows(UnsupportedOperationException.class, () -> this.mapOfSets.getSet("Key1").add(2));
	}

	@Test
	public void testAddAllWhenMutable_ShouldAddAll() {
		MapOfSets<String, Integer> otherMap = new MapOfSets<>();
		otherMap.addSet("Key3", Set.of(7, 8, 9));

		MapOfSets<String, Integer> mapOfSets = new MapOfSets<>(this.mapOfSets);
		assertFalse(mapOfSets.containsSet("Key3"));

		mapOfSets.addAll(otherMap);

		assertTrue(mapOfSets.containsSet("Key3"));
		assertEquals(Set.of(7, 8, 9), mapOfSets.getSet("Key3"));
	}
}