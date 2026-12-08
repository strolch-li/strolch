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
package li.strolch.xmlpers.test.model;

import org.junit.jupiter.api.Assertions;

/**
 * @author Robert von Burg <eitch@eitchnet.ch>
 */
@SuppressWarnings("nls")
public class ModelBuilder {

	public static final String RES_TYPE = "@subType";
	public static final String RES_TYPE_INEXISTANT = "@inexistant";
	public static final String RES_NAME = "@name";
	public static final String RES_NAME_MODIFIED = "@name_modified";
	public static final String RES_ID = "@id";

	public static final String PARAM_TYPE = "@paramType";
	public static final String PARAM_NAME = "@paramName";
	public static final String PARAM_ID = "@paramId";
	public static final String PARAM_VALUE_1 = "@paramValue1";
	public static final String PARAM_VALUE_2 = "@paramValue2";

	public static final long BOOK_ID = 10L;
	public static final String BOOK_TITLE = "Nick Hornby";
	public static final String BOOK_AUTHOR = "A long way down";
	public static final String BOOK_PRESS_1 = "Some press";
	public static final String BOOK_PRESS_2 = "Another press";
	public static final double BOOK_PRICE = 45.55D;

	public static MyModel createResource() {
		return createResource(RES_ID, RES_NAME, RES_TYPE);
	}

	public static MyModel createResource(String id) {
		return createResource(id, RES_NAME, RES_TYPE);
	}

	public static MyModel createResource(String id, String name, String type) {
		MyModel resource = new MyModel(id, name, type);
		MyParameter param = new MyParameter(PARAM_ID, PARAM_NAME, PARAM_TYPE, PARAM_VALUE_1);
		resource.addParameter(param);
		return resource;
	}

	public static void updateResource(MyModel resource) {
		resource.setName(RES_NAME_MODIFIED);
		resource.getParameterBy(PARAM_ID).setValue(PARAM_VALUE_2);
	}

	public static Book createBook() {
		return new Book(BOOK_ID, BOOK_TITLE, BOOK_AUTHOR, BOOK_PRESS_1, BOOK_PRICE);
	}

	public static Book createBook(long id, String title, String author, String press, double price) {
		return new Book(id, title, author, press, price);
	}

	public static void updateBook(Book book) {
		book.setPress(BOOK_PRESS_2);
	}

	public static void assertBook(Book book) {
		Assertions.assertNotNull(book);
		Assertions.assertEquals(BOOK_ID, book.getId().longValue());
		Assertions.assertEquals(BOOK_TITLE, book.getTitle());
		Assertions.assertEquals(BOOK_AUTHOR, book.getAuthor());
		Assertions.assertEquals(BOOK_PRESS_1, book.getPress());
		Assertions.assertEquals(BOOK_PRICE, book.getPrice(), 0.0);
	}

	public static void assertBookUpdated(Book book) {
		Assertions.assertNotNull(book);
		Assertions.assertEquals(BOOK_ID, book.getId().longValue());
		Assertions.assertEquals(BOOK_TITLE, book.getTitle());
		Assertions.assertEquals(BOOK_AUTHOR, book.getAuthor());
		Assertions.assertEquals(BOOK_PRESS_2, book.getPress());
		Assertions.assertEquals(BOOK_PRICE, book.getPrice(), 0.0);
	}

	public static void assertResource(MyModel resource) {
		Assertions.assertNotNull(resource);
		Assertions.assertEquals(RES_ID, resource.getId());
		Assertions.assertEquals(RES_NAME, resource.getName());
		Assertions.assertEquals(RES_TYPE, resource.getType());
		MyParameter param = resource.getParameterBy(PARAM_ID);
		Assertions.assertNotNull(param);
		Assertions.assertEquals(PARAM_ID, param.getId());
		Assertions.assertEquals(PARAM_NAME, param.getName());
		Assertions.assertEquals(PARAM_TYPE, param.getType());
		Assertions.assertEquals(PARAM_VALUE_1, param.getValue());
	}

	public static void assertResourceUpdated(MyModel resource) {
		Assertions.assertNotNull(resource);
		Assertions.assertEquals(RES_ID, resource.getId());
		Assertions.assertEquals(RES_NAME_MODIFIED, resource.getName());
		Assertions.assertEquals(RES_TYPE, resource.getType());
		MyParameter param = resource.getParameterBy(PARAM_ID);
		Assertions.assertNotNull(param);
		Assertions.assertEquals(PARAM_ID, param.getId());
		Assertions.assertEquals(PARAM_NAME, param.getName());
		Assertions.assertEquals(PARAM_TYPE, param.getType());
		Assertions.assertEquals(PARAM_VALUE_2, param.getValue());
	}
}
