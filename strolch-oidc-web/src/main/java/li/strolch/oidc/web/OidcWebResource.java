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

import com.google.gson.JsonObject;
import jakarta.servlet.http.Cookie;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.ws.rs.GET;
import jakarta.ws.rs.POST;
import jakarta.ws.rs.Path;
import jakarta.ws.rs.WebApplicationException;
import jakarta.ws.rs.core.Context;
import jakarta.ws.rs.core.HttpHeaders;
import jakarta.ws.rs.core.MediaType;
import jakarta.ws.rs.core.MultivaluedMap;
import jakarta.ws.rs.core.Response;
import jakarta.ws.rs.core.UriInfo;
import li.strolch.oidc.OidcException;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.time.Clock;
import java.util.List;
import java.util.Objects;

/**
 * Optional, application-registered browser endpoints for authorization-code OIDC. This resource verifies protocol
 * responses through the configured Strolch OIDC client, but delegates CSRF, authorization and session issuance to the
 * mandatory application hook. Transactions are bounded and process-local; clustered deployments need a shared atomic
 * transaction store before using this resource on multiple nodes.
 */
@Path(OidcWebConfiguration.RESOURCE_PATH)
public final class OidcWebResource {
	private static final Logger logger = LoggerFactory.getLogger(OidcWebResource.class);

	private final OidcWebConfiguration configuration;
	private final OidcWebClientProvider clientProvider;
	private final OidcWebApplication application;
	private final OidcWebTransactions transactions;

	public OidcWebResource(OidcWebConfiguration configuration, OidcWebClientProvider clientProvider,
			OidcWebApplication application) {
		this(configuration, clientProvider, application, Clock.systemUTC());
	}

	OidcWebResource(OidcWebConfiguration configuration, OidcWebClientProvider clientProvider,
			OidcWebApplication application, Clock clock) {
		this.configuration = Objects.requireNonNull(configuration);
		this.clientProvider = Objects.requireNonNull(clientProvider);
		this.application = Objects.requireNonNull(application);
		this.transactions = new OidcWebTransactions(Objects.requireNonNull(clock),
				configuration.maxPendingTransactions(), configuration.transactionLifetime());
	}

	@POST
	@Path(OidcWebConfiguration.LOGIN_PATH)
	public Response login(@Context HttpServletRequest request, @Context HttpHeaders headers) {
		validateSameOrigin(headers);
		jakarta.ws.rs.core.NewCookie revokedSessionCookie = this.application.validateLoginRequest(request, headers);
		OidcWebTransaction transaction;
		try {
			transaction = this.clientProvider.get().beginAuthorization();
		} catch (OidcException e) {
			logger.warn("oidc_web_initiation_failed reason=provider_unavailable");
			throw new WebApplicationException(Response.status(Response.Status.SERVICE_UNAVAILABLE).build());
		} catch (RuntimeException e) {
			logger.warn("oidc_web_initiation_failed type={}", e.getClass().getSimpleName());
			throw new WebApplicationException(Response.status(Response.Status.SERVICE_UNAVAILABLE).build());
		}

		String binding = this.transactions.add(transaction);
		if (binding == null)
			throw new WebApplicationException(Response.status(Response.Status.TOO_MANY_REQUESTS).build());

		JsonObject response = new JsonObject();
		response.addProperty("authorizationUri", transaction.authorizationUri().toString());
		Response.ResponseBuilder result = Response.ok(response.toString(), MediaType.APPLICATION_JSON_TYPE)
				.cookie(this.configuration.transactionCookie(binding, false))
				.header("Cache-Control", "no-store")
				.header("Pragma", "no-cache")
				.header("Referrer-Policy", "no-referrer");
		if (revokedSessionCookie != null)
			result.cookie(revokedSessionCookie);
		return result.build();
	}

	@GET
	@Path(OidcWebConfiguration.CALLBACK_PATH)
	public Response callback(@Context HttpServletRequest request, @Context UriInfo uriInfo) {
		OidcWebLoginResult.Outcome outcome = OidcWebLoginResult.Outcome.FAILED;
		jakarta.ws.rs.core.NewCookie sessionCookie = null;
		boolean consumedTransaction = false;
		try {
			MultivaluedMap<String, String> parameters = uriInfo.getQueryParameters();
			String state = single(parameters, "state");
			OidcWebTransaction transaction = this.transactions.take(transactionBinding(request), state);
			if (transaction != null) {
				consumedTransaction = true;
				if (parameters.containsKey("error")) {
					outcome = OidcWebLoginResult.Outcome.FAILED;
				} else {
					String code = single(parameters, "code");
					if (code != null && !code.isBlank()) {
						var identity = this.clientProvider.get()
								.exchangeAuthorizationResponse(transaction, state, code);
						OidcWebLoginResult result = Objects.requireNonNull(
								this.application.authenticate(identity, request));
						outcome = result.outcome();
						sessionCookie = result.sessionCookie();
					}
				}
			} else {
				logger.info("oidc_web_callback_rejected reason=unknown_or_used_transaction");
			}
		} catch (OidcException e) {
			logger.info("oidc_web_callback_rejected reason=protocol_validation_failed");
		} catch (RuntimeException e) {
			logger.warn("oidc_web_callback_failed type={}", e.getClass().getSimpleName());
		}

		Response.ResponseBuilder response = Response.seeOther(this.configuration.outcome(outcome))
				.header("Cache-Control", "no-store")
				.header("Pragma", "no-cache")
				.header("Referrer-Policy", "no-referrer")
				.header("X-Content-Type-Options", "nosniff");
		if (outcome == OidcWebLoginResult.Outcome.AUTHORIZED && sessionCookie != null)
			response.cookie(sessionCookie);
		if (consumedTransaction)
			response.cookie(this.configuration.transactionCookie("", true));
		return response.build();
	}

	private void validateSameOrigin(HttpHeaders headers) {
		List<String> authorization = headers.getRequestHeader(HttpHeaders.AUTHORIZATION);
		if (authorization != null)
			throw new WebApplicationException(Response.status(Response.Status.UNAUTHORIZED).build());
		List<String> origins = headers.getRequestHeader("Origin");
		if (origins == null || origins.size() != 1 || !sameOrigin(origins.getFirst()))
			throw new WebApplicationException(Response.status(Response.Status.FORBIDDEN).build());
		List<String> fetchSite = headers.getRequestHeader("Sec-Fetch-Site");
		if (fetchSite != null && (fetchSite.size() != 1 || !"same-origin".equals(fetchSite.getFirst())))
			throw new WebApplicationException(Response.status(Response.Status.FORBIDDEN).build());
	}

	private boolean sameOrigin(String value) {
		try {
			var supplied = java.net.URI.create(value);
			var callback = this.configuration.callbackUri();
			return supplied.isAbsolute() && supplied.getHost() != null && supplied.getRawUserInfo() == null
					&& supplied.getRawPath().isEmpty() && supplied.getRawQuery() == null
					&& supplied.getRawFragment() == null && supplied.getScheme().equalsIgnoreCase(callback.getScheme())
					&& supplied.getHost().equalsIgnoreCase(callback.getHost())
					&& effectivePort(supplied) == effectivePort(callback);
		} catch (IllegalArgumentException | NullPointerException e) {
			return false;
		}
	}

	private static int effectivePort(java.net.URI uri) {
		if (uri.getPort() >= 0)
			return uri.getPort();
		return "https".equalsIgnoreCase(uri.getScheme()) ? 443 : 80;
	}

	private String transactionBinding(HttpServletRequest request) {
		Cookie[] cookies = request.getCookies();
		if (cookies == null)
			return null;
		String binding = null;
		for (Cookie cookie : cookies) {
			if (!this.configuration.transactionCookie().equals(cookie.getName()))
				continue;
			if (binding != null)
				return null;
			binding = cookie.getValue();
		}
		return binding;
	}

	private static String single(MultivaluedMap<String, String> parameters, String name) {
		List<String> values = parameters.get(name);
		return values == null || values.size() != 1 ? null : values.getFirst();
	}
}