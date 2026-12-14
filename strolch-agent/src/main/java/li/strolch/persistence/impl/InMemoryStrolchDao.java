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

import li.strolch.model.StrolchRootElement;
import li.strolch.persistence.api.StrolchDao;
import li.strolch.persistence.api.StrolchPersistenceException;
import li.strolch.utils.collections.MapOfLists;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

import static java.util.stream.Collectors.toList;

public class InMemoryStrolchDao<T extends StrolchRootElement> implements StrolchDao<T> {

	private final MapOfLists<String, T> elements;

	public InMemoryStrolchDao() {
		this.elements = new MapOfLists<>();
	}

	public synchronized MapOfLists<String, T> getElements() {
		return new MapOfLists<>(this.elements);
	}

	@Override
	public boolean supportsPaging() {
		return true;
	}

	@Override
	public synchronized long querySize() {
		return this.elements.size();
	}

	@Override
	public synchronized long querySize(String... types) {
		long size = 0L;
		for (String type : types) {
			size += this.elements.size(type);
		}
		return size;
	}

	@Override
	public synchronized long querySize(T element) {
		return querySize(element.getType(), element.getId());
	}

	@Override
	public synchronized long querySize(String type, String id) {
		List<T> list = this.elements.getList(type);
		if (list == null || list.isEmpty())
			return 0L;
		return list.stream().anyMatch(e -> e.getId().equals(id)) ? 1L : 0L;
	}

	@Override
	public synchronized Set<String> queryTypes() throws StrolchPersistenceException {
		return new HashSet<>(this.elements.keySet());
	}

	@Override
	public synchronized List<T> queryAll() throws StrolchPersistenceException {
		return this.elements.values();
	}

	@Override
	public synchronized List<T> queryAll(long limit, long offset) throws StrolchPersistenceException {
		return this.elements.values().stream().skip(offset).limit(limit).collect(toList());
	}

	@Override
	public synchronized List<T> queryAll(String... types) throws StrolchPersistenceException {
		List<T> values = new ArrayList<>();
		for (String type : types) {
			if (this.elements.containsList(type))
				values.addAll(this.elements.getList(type));
		}
		return values;
	}

	@Override
	public synchronized List<T> queryAll(long limit, long offset, String... types) throws StrolchPersistenceException {
		return this.queryAll(types).stream().skip(offset).limit(limit).collect(toList());
	}

	@Override
	public synchronized void save(T element) throws StrolchPersistenceException {
		this.elements.addElement(element.getType(), element);
	}

	@Override
	public synchronized void saveAll(List<T> elements) throws StrolchPersistenceException {
		elements.forEach(this::save);
	}

	@Override
	public synchronized void update(T element) throws StrolchPersistenceException {
		save(element);
	}

	@Override
	public synchronized void updateAll(List<T> elements) throws StrolchPersistenceException {
		saveAll(elements);
	}

	@Override
	public synchronized void remove(T element) throws StrolchPersistenceException {
		this.elements.removeElement(element.getType(), element);
	}

	@Override
	public synchronized void removeAll(List<T> elements) throws StrolchPersistenceException {
		elements.forEach(this::remove);
	}

	@Override
	public synchronized long removeAll() throws StrolchPersistenceException {
		int size = this.elements.size();
		this.elements.clear();
		return size;
	}

	@Override
	public synchronized long removeAllBy(String type) throws StrolchPersistenceException {
		return this.elements.removeList(type).size();
	}

	@Override
	public synchronized T queryBy(String type, String id, int version) throws StrolchPersistenceException {
		List<T> list = this.elements.getList(type);
		if (list == null || list.isEmpty())
			return null;
		return list.stream().filter(e -> e.getId().equals(id)).findFirst().orElse(null);
	}

	@Override
	public List<T> queryVersionsFor(String type, String id) throws StrolchPersistenceException {
		throw new UnsupportedOperationException("Versioning is not supported!");
	}

	@Override
	public int queryLatestVersionFor(String type, String id) throws StrolchPersistenceException {
		return 0;
	}

	@Override
	public long queryVersionsSizeFor(String type, String id) throws StrolchPersistenceException {
		throw new UnsupportedOperationException("Versioning is not supported!");
	}

	@Override
	public void removeVersion(T element) throws StrolchPersistenceException {
		throw new UnsupportedOperationException("Versioning is not supported!");
	}

	@Override
	public void flush() throws StrolchPersistenceException {
		// do nothing
	}
}
