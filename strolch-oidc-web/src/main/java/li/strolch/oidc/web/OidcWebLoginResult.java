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

import jakarta.ws.rs.core.NewCookie;

/** Outcome of application authorization after OIDC protocol verification. */
public record OidcWebLoginResult(Outcome outcome, NewCookie sessionCookie) {
	public enum Outcome {
		AUTHORIZED,
		PENDING,
		DENIED,
		FAILED
	}

	public OidcWebLoginResult {
		if (outcome == null)
			throw new IllegalArgumentException("OIDC outcome is required");
		if (outcome != Outcome.AUTHORIZED && sessionCookie != null)
			throw new IllegalArgumentException("Only authorized OIDC outcomes may set an application session cookie");
		if (outcome == Outcome.AUTHORIZED && sessionCookie == null)
			throw new IllegalArgumentException("Authorized OIDC outcomes require an application session cookie");
	}

	public static OidcWebLoginResult authorized(NewCookie sessionCookie) {
		return new OidcWebLoginResult(Outcome.AUTHORIZED, sessionCookie);
	}

	public static OidcWebLoginResult pending() {
		return new OidcWebLoginResult(Outcome.PENDING, null);
	}

	public static OidcWebLoginResult denied() {
		return new OidcWebLoginResult(Outcome.DENIED, null);
	}

	public static OidcWebLoginResult failed() {
		return new OidcWebLoginResult(Outcome.FAILED, null);
	}
}