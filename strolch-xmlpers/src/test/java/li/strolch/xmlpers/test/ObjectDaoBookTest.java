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
package li.strolch.xmlpers.test;

import li.strolch.xmlpers.api.IoMode;
import li.strolch.xmlpers.api.ObjectDao;
import li.strolch.xmlpers.api.PersistenceConstants;
import li.strolch.xmlpers.api.PersistenceTransaction;
import li.strolch.xmlpers.objref.IdOfTypeRef;
import li.strolch.xmlpers.objref.ObjectRef;
import li.strolch.xmlpers.objref.TypeRef;
import li.strolch.xmlpers.test.impl.TestConstants;
import li.strolch.xmlpers.test.model.Book;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;
import java.util.Properties;

import static li.strolch.xmlpers.test.model.ModelBuilder.*;
import static org.junit.jupiter.api.Assertions.*;

/**
 * @author Robert von Burg <eitch@eitchnet.ch>
 */
public class ObjectDaoBookTest extends AbstractPersistenceTest {

	private static final String BASEPATH = "target/db/ObjectDaoTest/";

	@BeforeEach
	public void before() {
		cleanPath(BASEPATH);
	}

	private void setup(IoMode ioMode) {
		Properties properties = new Properties();
		properties.setProperty(PersistenceConstants.PROP_XML_IO_MOD, ioMode.name());
		properties.setProperty(PersistenceConstants.PROP_BASEPATH, BASEPATH + ioMode.name());
		setup(properties);
	}

	@Test
	public void testCrudSax() {
		setup(IoMode.SAX);
		testCrud();
	}

	@Test
	public void testCrudDom() {
		setup(IoMode.DOM);
		testCrud();
	}

	private void testCrud() {

		ObjectDao objectDao;

		// create new book
		Book book = createBook();
		try (PersistenceTransaction tx = this.persistenceManager.openTx()) {
			objectDao = tx.getObjectDao();
			objectDao.add(book);
		}

		// read book
		try (PersistenceTransaction tx = this.persistenceManager.openTx()) {
			IdOfTypeRef bookRef = tx
					.getManager()
					.getObjectRefCache()
					.getIdOfTypeRef(TestConstants.TYPE_BOOK, Long.toString(BOOK_ID));
			objectDao = tx.getObjectDao();
			book = objectDao.queryById(bookRef);
			assertBook(book);

			// modify book
			updateBook(book);
			objectDao.update(book);
		}

		// read modified book
		try (PersistenceTransaction tx = this.persistenceManager.openTx()) {
			IdOfTypeRef bookRef = tx
					.getManager()
					.getObjectRefCache()
					.getIdOfTypeRef(TestConstants.TYPE_BOOK, Long.toString(BOOK_ID));
			objectDao = tx.getObjectDao();
			book = objectDao.queryById(bookRef);
			assertBookUpdated(book);
		}

		// delete book
		try (PersistenceTransaction tx = this.persistenceManager.openTx()) {
			objectDao = tx.getObjectDao();
			objectDao.remove(book);
		}

		// fail to read
		try (PersistenceTransaction tx = this.persistenceManager.openTx()) {
			IdOfTypeRef bookRef = tx
					.getManager()
					.getObjectRefCache()
					.getIdOfTypeRef(TestConstants.TYPE_BOOK, Long.toString(BOOK_ID));
			objectDao = tx.getObjectDao();
			book = objectDao.queryById(bookRef);
			assertNull(book);

			// and create again
			book = createBook();
			assertBook(book);
			objectDao.add(book);
		}
	}

	@Test
	public void testBulkSax() {
		setup(IoMode.SAX);
		testBulk(IoMode.SAX);
	}

	@Test
	public void testBulkDom() {
		setup(IoMode.DOM);
		testBulk(IoMode.DOM);
	}

	@Test
	public void testPagingSax() {
		setup(IoMode.SAX);
		testPaging();
	}

	@Test
	public void testPagingDom() {
		setup(IoMode.DOM);
		testPaging();
	}

	private void testPaging() {
		List<Book> books = new ArrayList<>(10);
		for (int i = 0; i < 10; i++) {
			String title = "Paging Test Book. " + i;
			String author = "Nick Hornby";
			String press = "Penguin Books";
			double price = 21.30;

			Book book = createBook(i, title, author, press, price);
			books.add(book);
		}

		try (PersistenceTransaction tx = this.persistenceManager.openTx()) {
			ObjectDao objectDao = tx.getObjectDao();
			objectDao.addAll(books);
		}

		try (PersistenceTransaction tx = this.persistenceManager.openTx()) {
			TypeRef typeRef = tx.getManager().getObjectRefCache().getTypeRef(TestConstants.TYPE_BOOK);
			ObjectDao objectDao = tx.getObjectDao();

			List<Book> page1 = objectDao.queryAll(typeRef, file -> true, 3, 0);
			assertEquals(3, page1.size());
			assertEquals(Long.valueOf(0L), page1.get(0).getId());
			assertEquals(Long.valueOf(1L), page1.get(1).getId());
			assertEquals(Long.valueOf(2L), page1.get(2).getId());

			List<Book> page2 = objectDao.queryAll(typeRef, file -> true, 3, 3);
			assertEquals(3, page2.size());
			assertEquals(Long.valueOf(3L), page2.get(0).getId());
			assertEquals(Long.valueOf(4L), page2.get(1).getId());
			assertEquals(Long.valueOf(5L), page2.get(2).getId());

			List<Book> pageLast = objectDao.queryAll(typeRef, file -> true, 3, 9);
			assertEquals(1, pageLast.size());
			assertEquals(Long.valueOf(9L), pageLast.get(0).getId());

			List<Book> pageEmpty = objectDao.queryAll(typeRef, file -> true, 3, 10);
			assertEquals(0, pageEmpty.size());

			List<Book> reversePage1 = objectDao.queryAll(typeRef, true, file -> true, 3, 0);
			assertEquals(3, reversePage1.size());
			assertEquals(Long.valueOf(9L), reversePage1.get(0).getId());
			assertEquals(Long.valueOf(8L), reversePage1.get(1).getId());
			assertEquals(Long.valueOf(7L), reversePage1.get(2).getId());

			objectDao.removeAll(books);
		}
	}

	private void testBulk(IoMode ioMode) {

		// create a list of books
		List<Book> books = new ArrayList<>(10);
		for (int i = 0; i < 10; i++) {
			String title = "Bulk Test Book. " + i;
			String author = "Nick Hornby";
			String press = "Penguin Books";
			double price = 21.30;

			Book book = createBook(i, title, author, press, price);
			books.add(book);
		}

		// save all
		try (PersistenceTransaction tx = this.persistenceManager.openTx()) {
			ObjectDao objectDao = tx.getObjectDao();
			objectDao.addAll(books);
			books.clear();
		}

		// query all
		try (PersistenceTransaction tx = this.persistenceManager.openTx()) {
			TypeRef typeRef = tx.getManager().getObjectRefCache().getTypeRef(TestConstants.TYPE_BOOK);
			ObjectDao objectDao = tx.getObjectDao();
			books = objectDao.queryAll(typeRef, file -> true);
			assertEquals(10, books.size(), "Expected to find 10 entries!");

			// delete them all
			objectDao.removeAll(books);
		}

		// now query them again
		try (PersistenceTransaction tx = this.persistenceManager.openTx()) {
			TypeRef typeRef = tx.getManager().getObjectRefCache().getTypeRef(TestConstants.TYPE_BOOK);
			ObjectDao objectDao = tx.getObjectDao();
			books = objectDao.queryAll(typeRef, file -> true);
			assertEquals(0, books.size(), "Expected to find 0 entries!");
		}
	}

	@Test
	public void shouldPersistById() {
		setup(IoMode.SAX);

		String classType = TestConstants.TYPE_BOOK;
		long id = System.currentTimeMillis();
		String title = "About a boy";
		String author = "Nick Hornby";
		String press = "Penguin Books";
		double price = 21.30;

		// create a book
		try (PersistenceTransaction tx = this.persistenceManager.openTx()) {
			Book book = createBook(id, title, author, press, price);
			tx.getObjectDao().add(book);
		}

		// read by id
		try (PersistenceTransaction tx = this.persistenceManager.openTx()) {
			ObjectRef objectRef = tx.getManager().getObjectRefCache().getIdOfTypeRef(classType, Long.toString(id));
			Book book = tx.getObjectDao().queryById(objectRef);
			assertNotNull(book, "Expected to read book by ID");
		}

		// delete by id
		try (PersistenceTransaction tx = this.persistenceManager.openTx()) {
			ObjectRef objectRef = tx.getManager().getObjectRefCache().getIdOfTypeRef(classType, Long.toString(id));
			tx.getObjectDao().removeById(objectRef);
		}

		// fail to read by id
		try (PersistenceTransaction tx = this.persistenceManager.openTx()) {
			ObjectRef objectRef = tx.getManager().getObjectRefCache().getIdOfTypeRef(classType, Long.toString(id));
			Book book = tx.getObjectDao().queryById(objectRef);
			assertNull(book, "Expected that book was deleted by ID, thus can not be read anymore");
		}
	}
}
