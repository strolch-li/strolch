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
package li.strolch.oidc;

import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.time.Instant;
import java.util.concurrent.atomic.AtomicBoolean;

public final class OidcAuthorizationTransaction {

	private final URI authorizationUri;
	private final String state;
	private final String nonce;
	private final String codeVerifier;
	private final String clientBinding;
	private final Instant expiresAt;
	private final AtomicBoolean consumed;

	OidcAuthorizationTransaction(URI authorizationUri, String state, String nonce, String codeVerifier,
			String clientBinding, Instant expiresAt) {
		this.authorizationUri = authorizationUri;
		this.state = state;
		this.nonce = nonce;
		this.codeVerifier = codeVerifier;
		this.clientBinding = clientBinding;
		this.expiresAt = expiresAt;
		this.consumed = new AtomicBoolean();
	}

	public URI authorizationUri() {
		return this.authorizationUri;
	}

	public String state() {
		return this.state;
	}

	public Instant expiresAt() {
		return this.expiresAt;
	}

	String nonce() {
		return this.nonce;
	}

	String codeVerifier() {
		return this.codeVerifier;
	}

	String clientBinding() {
		return this.clientBinding;
	}

	boolean consume(String callbackState, Instant now) throws OidcException {
		if (callbackState == null || callbackState.length() != this.state.length()
				|| !MessageDigest.isEqual(this.state.getBytes(StandardCharsets.US_ASCII),
				callbackState.getBytes(StandardCharsets.US_ASCII)))
			throw new OidcException("OIDC state validation failed");
		if (!now.isBefore(this.expiresAt))
			throw new OidcException("OIDC authorization transaction expired");
		if (!this.consumed.compareAndSet(false, true))
			throw new OidcException("OIDC authorization transaction was already consumed");
		return true;
	}
}