/*
 * Copyright (c) 2013-2026 Robert von Burg <eitch@eitchnet.ch>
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
package li.strolch.rest.helper;

import jakarta.servlet.http.Cookie;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class ServletRequestHelperTest {
	@Test
	void redactsCredentialAndOidcTransactionHeadersButPreservesOrdinaryHeaders() {
		assertTrue(ServletRequestHelper.isSensitiveHeader("Authorization"));
		assertTrue(ServletRequestHelper.isSensitiveHeader("X-OIDC-State"));
		assertTrue(ServletRequestHelper.isSensitiveHeader("X-Code-Verifier"));
		assertTrue(ServletRequestHelper.isSensitiveHeader("X-OIDC-Code"));
		assertTrue(ServletRequestHelper.isSensitiveHeader("X-API-Key"));
		assertFalse(ServletRequestHelper.isSensitiveHeader("Accept"));
	}

	@Test
	void redactsQueryCookiesAndSessionIdentifiers() {
		assertEquals("(redacted)", ServletRequestHelper.queryForLog("code=authorization-code&state=sensitive-state"));
		assertEquals("(none)", ServletRequestHelper.queryForLog(null));
		assertEquals("***", ServletRequestHelper.cookieValueForLog(new Cookie("Session", "session-secret")));
		assertEquals("***", ServletRequestHelper.sessionIdForLog("session-secret"));
		assertEquals("(none)", ServletRequestHelper.sessionIdForLog(null));
	}
}