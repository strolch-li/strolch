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

import li.strolch.oidc.OidcAuthorizationTransaction;
import li.strolch.oidc.OidcException;
import li.strolch.oidc.StrolchOidcClient;
import li.strolch.oidc.VerifiedOidcIdentity;

import java.net.URI;
import java.time.Instant;
import java.util.Objects;

/** Adapts the protocol client to the browser resource's narrow transaction interface. */
public final class StrolchOidcWebClient implements OidcWebClient {

	private record WebTransaction(OidcAuthorizationTransaction transaction) implements OidcWebTransaction {
		@Override
		public URI authorizationUri() {
			return this.transaction.authorizationUri();
		}

		@Override
		public String state() {
			return this.transaction.state();
		}

		@Override
		public Instant expiresAt() {
			return this.transaction.expiresAt();
		}
	}

	private final StrolchOidcClient client;

	public StrolchOidcWebClient(StrolchOidcClient client) {
		this.client = Objects.requireNonNull(client);
	}

	@Override
	public OidcWebTransaction beginAuthorization() throws OidcException {
		return new WebTransaction(this.client.beginAuthorization());
	}

	@Override
	public VerifiedOidcIdentity exchangeAuthorizationResponse(OidcWebTransaction transaction, String callbackState,
			String authorizationCode) throws OidcException {
		if (!(transaction instanceof WebTransaction webTransaction))
			throw new OidcException("OIDC authorization transaction was not created by this client");
		return this.client.exchangeAuthorizationResponse(webTransaction.transaction(), callbackState, authorizationCode);
	}
}