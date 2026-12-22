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

import jakarta.servlet.http.HttpServletRequest;
import jakarta.ws.rs.core.HttpHeaders;
import li.strolch.oidc.VerifiedOidcIdentity;

import java.util.List;

/**
 * Trusted application hooks for self-service external-identity linking. Implementations must enforce application CSRF
 * policy, validate the active session, and use the core privilege handler for password checks, binding and unlinking.
 */
public interface OidcWebLinkApplication {
	/**
	 * Validates the current local session and CSRF token, reauthenticates its local password, and returns a server-derived
	 * account/session identity. The supplied password array is cleared by the web resource after this call.
	 */
	OidcWebLinkSession beginLink(HttpServletRequest request, HttpHeaders headers, String providerId, char[] password);

	/** Returns the currently validated application session for pending-stage listing. */
	OidcWebLinkSession currentLinkSession(HttpServletRequest request, HttpHeaders headers);

	/**
	 * Revalidates CSRF, the exact initiating account and session, account state, and expiry, then commits the already
	 * verified provider identity to that account.
	 */
	void confirmLink(HttpServletRequest request, HttpHeaders headers, OidcWebLinkSession initiatingSession,
			VerifiedOidcIdentity identity);

	/** Lists only the bindings belonging to the currently validated local account. */
	List<OidcWebIdentityBinding> listLinkedIdentities(HttpServletRequest request, HttpHeaders headers);

	/** Revalidates CSRF and the current local account, verifies the supplied password, and unlinks only that account's binding. */
	void unlinkIdentity(HttpServletRequest request, HttpHeaders headers, OidcWebIdentityBinding binding,
			char[] password);
}