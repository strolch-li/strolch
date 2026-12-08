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
import jakarta.ws.rs.client.Entity;
import jakarta.ws.rs.core.MediaType;
import jakarta.ws.rs.core.Response;
import jakarta.ws.rs.core.Response.Status;
import org.junit.jupiter.api.Test;

import java.util.Base64;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * @author Robert von Burg <eitch@eitchnet.ch>
 */
@SuppressWarnings("nls")
public class AuthenticationTest extends AbstractRestfulTest {

	@Test
	public void shouldAuthenticate() {
		String authToken = authenticate("jill", "jill");
		logout("jill", authToken);
	}

	@Test
	public void shouldNotAuthenticate() {

		// login
		JsonObject login = new JsonObject();
		login.addProperty("username", "jill");
		login.addProperty("password", Base64.getEncoder().encodeToString("blabla".getBytes()));
		Entity<String> entity = Entity.entity(login.toString(), MediaType.APPLICATION_JSON);

		try (Response result = target().path(AUTHENTICATION_PATH).request(MediaType.APPLICATION_JSON).post(entity)) {
			assertEquals(Status.UNAUTHORIZED.getStatusCode(), result.getStatus());
		}
	}

	@Test
	public void shouldNotFailLogoutIllegalSession() {

		// logout
		try (Response result = target()
				.path(AUTHENTICATION_PATH + "/blabla")
				.request(MediaType.APPLICATION_JSON)
				.delete()) {
			assertEquals(Status.OK.getStatusCode(), result.getStatus());
		}
	}

	@Test
	public void shouldAuthenticateWithBasicAuth() {
		String basicAuth = "Basic " + Base64.getEncoder().encodeToString("admin:admin".getBytes());
		try (Response result = target()
				.path("strolch/privilege/tokens")
				.request(MediaType.APPLICATION_JSON)
				.header("Authorization", basicAuth)
				.get()) {
			assertEquals(Status.OK.getStatusCode(), result.getStatus());
		}
	}

	@Test
	public void shouldNotAuthenticateWithInvalidBasicAuth() {
		String basicAuth = "Basic " + Base64.getEncoder().encodeToString("admin:wrongpassword".getBytes());
		try (Response result = target()
				.path("strolch/privilege/tokens")
				.request(MediaType.APPLICATION_JSON)
				.header("Authorization", basicAuth)
				.get()) {
			assertEquals(Status.UNAUTHORIZED.getStatusCode(), result.getStatus());
		}
	}
}
