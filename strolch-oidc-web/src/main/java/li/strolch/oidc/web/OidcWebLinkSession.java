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
package li.strolch.oidc.web;

import java.time.Instant;
import java.util.Objects;

/** Server-validated account and session identity for one self-service linking ceremony. */
public record OidcWebLinkSession(String userId, String sessionId, Instant expiresAt) {

	public OidcWebLinkSession {
		if (userId == null || userId.isBlank())
			throw new IllegalArgumentException("userId must not be empty");
		if (sessionId == null || sessionId.isBlank())
			throw new IllegalArgumentException("sessionId must not be empty");
		Objects.requireNonNull(expiresAt, "expiresAt must not be null");
	}

	@Override
	public String toString() {
		return "OidcWebLinkSession[redacted]";
	}
}