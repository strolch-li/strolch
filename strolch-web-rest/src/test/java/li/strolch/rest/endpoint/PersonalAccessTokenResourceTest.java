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
package li.strolch.rest.endpoint;

import com.google.gson.JsonArray;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import jakarta.ws.rs.client.Entity;
import jakarta.ws.rs.core.MediaType;
import jakarta.ws.rs.core.Response;
import li.strolch.rest.inspector.test.AbstractRestfulTest;
import li.strolch.utils.iso8601.ISO8601;
import org.junit.jupiter.api.Test;

import java.time.ZonedDateTime;
import java.util.Base64;

import static org.junit.jupiter.api.Assertions.*;

public class PersonalAccessTokenResourceTest extends AbstractRestfulTest {

	@Override
	protected void logout(String authToken) {
		logout("admin", authToken);
	}

	@Test
	public void shouldManagePersonalAccessTokens() {
		String authToken = authenticate("admin", "admin");

		try {
			// 1. Get tokens (should be empty)
			try (Response response = target()
					.path("strolch/privilege/tokens")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", authToken)
					.get()) {
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
				JsonArray tokens = JsonParser.parseString(response.readEntity(String.class)).getAsJsonArray();
				assertEquals(0, tokens.size());
			}

			// 2. Create a token
			JsonObject createArg = new JsonObject();
			createArg.addProperty("name", "REST Test Token");
			createArg.addProperty("validFrom", ISO8601.toString(ZonedDateTime.now()));
			createArg.addProperty("validTo", ISO8601.toString(ZonedDateTime.now().plusDays(7)));

			try (Response response = target()
					.path("strolch/privilege/tokens")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", authToken)
					.post(Entity.json(createArg.toString()))) {
				if (response.getStatus() != Response.Status.OK.getStatusCode()) {
					String body = response.readEntity(String.class);
					logger.error("[DEBUG_LOG] Create PAT failed: : {} {}", response.getStatus(), body);
					fail(body);
				}
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
				JsonObject result = JsonParser.parseString(response.readEntity(String.class)).getAsJsonObject();
				String rawToken = result.get("token").getAsString();
				assertNotNull(rawToken);
				assertTrue(rawToken.contains(":"));
			}

			// 3. Get tokens (should have 1)
			String tokenId;
			try (Response response = target()
					.path("strolch/privilege/tokens")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", authToken)
					.get()) {
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
				JsonArray tokens = JsonParser.parseString(response.readEntity(String.class)).getAsJsonArray();
				assertEquals(1, tokens.size());
				JsonObject token = tokens.get(0).getAsJsonObject();
				assertEquals("REST Test Token", token.get("name").getAsString());
				tokenId = token.get("tokenId").getAsString();
			}

			// 4. Remove the token
			try (Response response = target()
					.path("strolch/privilege/tokens/" + tokenId)
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", authToken)
					.delete()) {
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
			}

			// 5. Get tokens (should be empty again)
			try (Response response = target()
					.path("strolch/privilege/tokens")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", authToken)
					.get()) {
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
				JsonArray tokens = JsonParser.parseString(response.readEntity(String.class)).getAsJsonArray();
				assertEquals(0, tokens.size());
			}

		} finally {
			logout(authToken);
		}
	}

	@Test
	public void shouldAuthenticateWithPersonalAccessTokensViaBasicAndBearerAuth() {
		String authToken = authenticate("admin", "admin");
		String rawToken;
		String tokenId;

		try {
			// 1. Create a token
			JsonObject createArg = new JsonObject();
			createArg.addProperty("name", "Auth Test Token");
			createArg.addProperty("validFrom", ISO8601.toString(ZonedDateTime.now()));
			createArg.addProperty("validTo", ISO8601.toString(ZonedDateTime.now().plusDays(7)));

			try (Response response = target()
					.path("strolch/privilege/tokens")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", authToken)
					.post(Entity.json(createArg.toString()))) {
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
				JsonObject result = JsonParser.parseString(response.readEntity(String.class)).getAsJsonObject();
				rawToken = result.get("token").getAsString();
				assertNotNull(rawToken);
				assertTrue(rawToken.contains(":"));
			}

			String[] tokenParts = rawToken.split(":", 2);
			tokenId = tokenParts[0];
			String tokenValue = tokenParts[1];

			// 2. Test Basic Auth: username = tokenId, password = tokenValue
			String basicHeader1 = "Basic " + Base64.getEncoder().encodeToString((tokenId + ":" + tokenValue).getBytes());
			try (Response response = target()
					.path("strolch/privilege/tokens")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", basicHeader1)
					.get()) {
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
				JsonArray tokens = JsonParser.parseString(response.readEntity(String.class)).getAsJsonArray();
				assertEquals(1, tokens.size());
			}

			// 3. Test Basic Auth: username = admin, password = rawToken (tokenId:tokenValue)
			String basicHeader2 = "Basic " + Base64.getEncoder().encodeToString(("admin:" + rawToken).getBytes());
			try (Response response = target()
					.path("strolch/privilege/tokens")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", basicHeader2)
					.get()) {
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
				JsonArray tokens = JsonParser.parseString(response.readEntity(String.class)).getAsJsonArray();
				assertEquals(1, tokens.size());
			}

			// 4. Test Basic Auth: username = rawToken, password = ""
			String basicHeader3 = "Basic " + Base64.getEncoder().encodeToString((rawToken + ":").getBytes());
			try (Response response = target()
					.path("strolch/privilege/tokens")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", basicHeader3)
					.get()) {
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
				JsonArray tokens = JsonParser.parseString(response.readEntity(String.class)).getAsJsonArray();
				assertEquals(1, tokens.size());
			}

			// 5. Test Basic Auth: username = rawToken, password = "dummy"
			String basicHeader4 = "Basic " + Base64.getEncoder().encodeToString((rawToken + ":dummy").getBytes());
			try (Response response = target()
					.path("strolch/privilege/tokens")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", basicHeader4)
					.get()) {
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
				JsonArray tokens = JsonParser.parseString(response.readEntity(String.class)).getAsJsonArray();
				assertEquals(1, tokens.size());
			}

			// 6. Test Bearer Auth: Authorization: Bearer <rawToken>
			try (Response response = target()
					.path("strolch/privilege/tokens")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", "Bearer " + rawToken)
					.get()) {
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
				JsonArray tokens = JsonParser.parseString(response.readEntity(String.class)).getAsJsonArray();
				assertEquals(1, tokens.size());
			}

			// 7. Test Direct Header: Authorization: <rawToken>
			try (Response response = target()
					.path("strolch/privilege/tokens")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", rawToken)
					.get()) {
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
				JsonArray tokens = JsonParser.parseString(response.readEntity(String.class)).getAsJsonArray();
				assertEquals(1, tokens.size());
			}

			// 8. Test invalid Basic Auth token value: should fail with 401 UNAUTHORIZED
			String invalidBasicHeader = "Basic " + Base64.getEncoder().encodeToString((tokenId + ":invalidSecret").getBytes());
			try (Response response = target()
					.path("strolch/privilege/tokens")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", invalidBasicHeader)
					.get()) {
				assertEquals(Response.Status.UNAUTHORIZED.getStatusCode(), response.getStatus());
			}

			// 9. Test invalid Bearer token: should fail with 401 UNAUTHORIZED
			try (Response response = target()
					.path("strolch/privilege/tokens")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", "Bearer " + tokenId + ":invalidSecret")
					.get()) {
				assertEquals(Response.Status.UNAUTHORIZED.getStatusCode(), response.getStatus());
			}

			// 10. Clean up: remove the token
			try (Response response = target()
					.path("strolch/privilege/tokens/" + tokenId)
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", authToken)
					.delete()) {
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
			}

			// 11. After removal, authenticating with the revoked PAT should fail
			try (Response response = target()
					.path("strolch/privilege/tokens")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", basicHeader1)
					.get()) {
				assertEquals(Response.Status.UNAUTHORIZED.getStatusCode(), response.getStatus());
			}

		} finally {
			logout(authToken);
		}
	}

	@Test
	public void shouldCreateAndGetTokensForOtherUser() {
		String authToken = authenticate("admin", "admin");

		try {
			// 1. Create a token for bob
			JsonObject createArg = new JsonObject();
			createArg.addProperty("username", "bob");
			createArg.addProperty("name", "Bob REST Token");
			createArg.addProperty("validFrom", ISO8601.toString(ZonedDateTime.now()));
			createArg.addProperty("validTo", ISO8601.toString(ZonedDateTime.now().plusDays(7)));

			String rawToken;
			try (Response response = target()
					.path("strolch/privilege/tokens")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", authToken)
					.post(Entity.json(createArg.toString()))) {
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
				JsonObject result = JsonParser.parseString(response.readEntity(String.class)).getAsJsonObject();
				rawToken = result.get("token").getAsString();
				assertNotNull(rawToken);
			}

			// 2. Query tokens for bob using ?username=bob
			String tokenId;
			try (Response response = target()
					.path("strolch/privilege/tokens")
					.queryParam("username", "bob")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", authToken)
					.get()) {
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
				JsonArray tokens = JsonParser.parseString(response.readEntity(String.class)).getAsJsonArray();
				assertEquals(1, tokens.size());
				JsonObject tokenObj = tokens.get(0).getAsJsonObject();
				assertEquals("Bob REST Token", tokenObj.get("name").getAsString());
				assertEquals("bob", tokenObj.get("username").getAsString());
				tokenId = tokenObj.get("tokenId").getAsString();
			}

			// 3. Authenticate with bob's token
			try (Response response = target()
					.path("strolch/privilege/tokens")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", "Bearer " + rawToken)
					.get()) {
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
				JsonArray tokens = JsonParser.parseString(response.readEntity(String.class)).getAsJsonArray();
				assertEquals(1, tokens.size());
				assertEquals("bob", tokens.get(0).getAsJsonObject().get("username").getAsString());
			}

			// 4. Remove token
			try (Response response = target()
					.path("strolch/privilege/tokens/" + tokenId)
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", authToken)
					.delete()) {
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
			}

			// 5. Query tokens for bob again
			try (Response response = target()
					.path("strolch/privilege/tokens")
					.queryParam("username", "bob")
					.request(MediaType.APPLICATION_JSON)
					.header("Authorization", authToken)
					.get()) {
				assertEquals(Response.Status.OK.getStatusCode(), response.getStatus());
				JsonArray tokens = JsonParser.parseString(response.readEntity(String.class)).getAsJsonArray();
				assertEquals(0, tokens.size());
			}

		} finally {
			logout(authToken);
		}
	}
}
