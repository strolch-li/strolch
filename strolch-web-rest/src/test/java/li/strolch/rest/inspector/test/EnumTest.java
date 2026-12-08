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
package li.strolch.rest.inspector.test;

import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import jakarta.ws.rs.core.HttpHeaders;
import jakarta.ws.rs.core.MediaType;
import jakarta.ws.rs.core.Response;
import jakarta.ws.rs.core.Response.Status;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.Locale;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;

/**
 * @author Robert von Burg <eitch@eitchnet.ch>
 */
public class EnumTest extends AbstractRestfulTest {

	private static final String ROOT_PATH = "strolch/enums";
	private String authToken;

	@BeforeEach
	public void before() {
		this.authToken = authenticate();
	}

	@AfterEach
	public void after() {
		if (this.authToken != null)
			logout(this.authToken);
	}

	@Test
	public void shouldQuerySex() {

		// query
		Response result = target()
				.path(ROOT_PATH + "/sex")
				.request(MediaType.APPLICATION_JSON)
				.header(HttpHeaders.AUTHORIZATION, this.authToken)
				.get();
		assertEquals(Status.OK.getStatusCode(), result.getStatus());
		String strolchEnumS = result.readEntity(String.class);
		assertNotNull(strolchEnumS);
		JsonObject strolchEnumJ = JsonParser.parseString(strolchEnumS).getAsJsonObject();
		assertEquals("sex", strolchEnumJ.get("name").getAsString());
		assertEquals(4, strolchEnumJ.get("values").getAsJsonArray().size());
	}

	@Test
	public void shouldQuerySalutation() {

		// query
		Response result = target()
				.path(ROOT_PATH + "/salutation")
				.request(MediaType.APPLICATION_JSON)
				.header(HttpHeaders.AUTHORIZATION, this.authToken)
				.get();
		assertEquals(Status.OK.getStatusCode(), result.getStatus());
		String strolchEnumS = result.readEntity(String.class);
		assertNotNull(strolchEnumS);
		JsonObject strolchEnumJ = JsonParser.parseString(strolchEnumS).getAsJsonObject();
		assertEquals("salutation", strolchEnumJ.get("name").getAsString());
		assertEquals(3, strolchEnumJ.get("values").getAsJsonArray().size());
		assertEquals("Mr",
				strolchEnumJ.get("values").getAsJsonArray().get(0).getAsJsonObject().get("value").getAsString());
	}

	@Test
	public void shouldQueryGermanSalutation() {

		// query
		Response result = target()
				.path(ROOT_PATH + "/salutation/" + Locale.GERMAN.toLanguageTag())
				.request(MediaType.APPLICATION_JSON)
				.header(HttpHeaders.AUTHORIZATION, this.authToken)
				.get();
		assertEquals(Status.OK.getStatusCode(), result.getStatus());
		String strolchEnumS = result.readEntity(String.class);
		assertNotNull(strolchEnumS);
		JsonObject strolchEnumJ = JsonParser.parseString(strolchEnumS).getAsJsonObject();
		assertEquals("salutation", strolchEnumJ.get("name").getAsString());
		assertEquals(3, strolchEnumJ.get("values").getAsJsonArray().size());
		assertEquals("Herr",
				strolchEnumJ.get("values").getAsJsonArray().get(0).getAsJsonObject().get("value").getAsString());
	}
}
