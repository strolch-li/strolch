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

import com.google.gson.JsonArray;
import com.google.gson.JsonObject;
import jakarta.servlet.http.Cookie;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.ws.rs.Consumes;
import jakarta.ws.rs.GET;
import jakarta.ws.rs.POST;
import jakarta.ws.rs.Path;
import jakarta.ws.rs.Produces;
import jakarta.ws.rs.WebApplicationException;
import jakarta.ws.rs.core.Context;
import jakarta.ws.rs.core.HttpHeaders;
import jakarta.ws.rs.core.MediaType;
import jakarta.ws.rs.core.MultivaluedMap;
import jakarta.ws.rs.core.Response;
import jakarta.ws.rs.core.UriInfo;
import li.strolch.oidc.OidcException;
import li.strolch.oidc.web.OidcWebLinkTransactions.LinkAuthorization;
import li.strolch.oidc.web.OidcWebLinkTransactions.PendingStage;
import li.strolch.oidc.web.OidcWebLinkTransactions.StagedCookie;
import li.strolch.oidc.web.OidcWebLinkTransactions.StagedIdentity;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.net.URI;
import java.security.MessageDigest;
import java.nio.charset.StandardCharsets;
import java.time.Clock;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.regex.Pattern;

/**
 * Opt-in same-origin browser ceremony for explicitly linking a verified provider identity to a local account.
 * Transactions and staged identities are bounded, one-use and process-local; clustered deployments need a shared
 * atomic implementation before registering this resource on multiple nodes.
 */
@Path(OidcWebLinkConfiguration.RESOURCE_PATH)
public final class OidcWebLinkResource {
	private static final Logger logger = LoggerFactory.getLogger(OidcWebLinkResource.class);
	private static final Pattern PROVIDER_ID = Pattern.compile("[A-Za-z0-9._-]{1,64}");
	private static final Pattern TOKEN = Pattern.compile("[A-Za-z0-9_-]{43}");

	private final OidcWebLinkConfiguration configuration;
	private final Map<String, OidcWebClientProvider> providers;
	private final OidcWebLinkApplication application;
	private final OidcWebLinkTransactions transactions;
	private final Clock clock;

	public OidcWebLinkResource(OidcWebLinkConfiguration configuration,
			Map<String, OidcWebClientProvider> providers, OidcWebLinkApplication application) {
		this(configuration, providers, application, Clock.systemUTC());
	}

	OidcWebLinkResource(OidcWebLinkConfiguration configuration, Map<String, OidcWebClientProvider> providers,
			OidcWebLinkApplication application, Clock clock) {
		this.configuration = Objects.requireNonNull(configuration);
		this.application = Objects.requireNonNull(application);
		this.clock = Objects.requireNonNull(clock);
		Map<String, OidcWebClientProvider> configuredProviders = Map.copyOf(providers);
		if (configuredProviders.isEmpty())
			throw new IllegalArgumentException("At least one server-configured OIDC link provider is required");
		for (Map.Entry<String, OidcWebClientProvider> entry : configuredProviders.entrySet()) {
			if (entry.getKey() == null || !PROVIDER_ID.matcher(entry.getKey()).matches()
					|| entry.getValue() == null)
				throw new IllegalArgumentException("OIDC link providers must have valid server-configured identifiers");
		}
		this.providers = configuredProviders;
		this.transactions = new OidcWebLinkTransactions(clock, configuration.maxPendingTransactions(),
				configuration.transactionLifetime());
	}

	@POST
	@Path(OidcWebLinkConfiguration.START_PATH)
	@Consumes(MediaType.APPLICATION_JSON)
	@Produces(MediaType.APPLICATION_JSON)
	public Response start(@Context HttpServletRequest request, @Context HttpHeaders headers, JsonObject body) {
		validateSameOrigin(headers);
		if (body == null || body.size() != 2 || !isString(body, "providerId") || !isString(body, "password"))
			throw response(Response.Status.BAD_REQUEST);
		String providerId = body.get("providerId").getAsString();
		OidcWebClientProvider provider = this.providers.get(providerId);
		if (provider == null)
			throw response(Response.Status.BAD_REQUEST);
		char[] password = body.get("password").getAsString().toCharArray();
		OidcWebLinkSession initiatingSession;
		try {
			initiatingSession = Objects.requireNonNull(
					this.application.beginLink(request, headers, providerId, password));
		} catch (RuntimeException e) {
			logger.info("oidc_link_start_denied type={}", e.getClass().getSimpleName());
			throw response(Response.Status.FORBIDDEN);
		} finally {
			Arrays.fill(password, '\0');
		}

		if (!this.clock.instant().isBefore(initiatingSession.expiresAt()))
			throw response(Response.Status.UNAUTHORIZED);
		OidcWebTransaction transaction;
		try {
			transaction = provider.get().beginAuthorization();
		} catch (OidcException | RuntimeException e) {
			logger.warn("oidc_link_start_failed reason=provider_unavailable");
			throw response(Response.Status.SERVICE_UNAVAILABLE);
		}
		String binding = this.transactions.add(transaction, providerId, initiatingSession);
		if (binding == null)
			throw response(Response.Status.TOO_MANY_REQUESTS);

		JsonObject result = new JsonObject();
		result.addProperty("authorizationUri", transaction.authorizationUri().toString());
		return Response.ok(result.toString(), MediaType.APPLICATION_JSON_TYPE)
				.cookie(this.configuration.transactionCookie(binding, false))
				.header("Cache-Control", "no-store")
				.header("Pragma", "no-cache")
				.header("Referrer-Policy", "no-referrer")
				.build();
	}

	@GET
	@Path(OidcWebLinkConfiguration.CALLBACK_PATH)
	public Response callback(@Context HttpServletRequest request, @Context UriInfo uriInfo) {
		return callback(request.getCookies(), uriInfo.getQueryParameters());
	}

	Response callback(Cookie[] cookies, MultivaluedMap<String, String> parameters) {
		String state = single(parameters, "state");
		String binding = this.transactions.bindingForState(state);
		String cookieBinding = transactionCookie(cookies, binding);
		if (binding == null || cookieBinding == null || !constantTimeEquals(binding, cookieBinding)
				|| !validCallbackParameters(parameters))
			return failedCallback(null, false);

		LinkAuthorization transaction = this.transactions.take(binding, state);
		if (transaction == null)
			return failedCallback(binding, false);

		try {
			if (parameters.containsKey("error"))
				return failedCallback(binding, true);
			String code = single(parameters, "code");
			if (code == null || code.isBlank())
				return failedCallback(binding, true);
			OidcWebClientProvider provider = this.providers.get(transaction.providerId());
			if (provider == null)
				return failedCallback(binding, true);
			var identity = provider.get().exchangeAuthorizationResponse(transaction.transaction(), state, code);
			StagedCookie staged = this.transactions.stage(transaction, identity);
			if (staged == null)
				return failedCallback(binding, true);
			return Response.seeOther(this.configuration.confirmationUri())
				.cookie(this.configuration.transactionCookie(binding, true))
				.cookie(this.configuration.confirmationCookie(staged.stageId(), staged.cookieToken(), false))
				.header("Cache-Control", "no-store")
				.header("Pragma", "no-cache")
				.header("Referrer-Policy", "no-referrer")
				.header("X-Content-Type-Options", "nosniff")
				.build();
		} catch (OidcException e) {
			logger.info("oidc_link_callback_rejected reason=protocol_validation_failed");
			return failedCallback(binding, true);
		} catch (RuntimeException e) {
			logger.warn("oidc_link_callback_failed type={}", e.getClass().getSimpleName());
			return failedCallback(binding, true);
		}
	}

	@GET
	@Path(OidcWebLinkConfiguration.PENDING_PATH)
	@Produces(MediaType.APPLICATION_JSON)
	public Response pending(@Context HttpServletRequest request, @Context HttpHeaders headers) {
		validateSameOriginIfPresent(headers);
		OidcWebLinkSession session = this.application.currentLinkSession(request, headers);
		JsonArray result = new JsonArray();
		for (PendingStage stage : this.transactions.listStages(session)) {
			JsonObject item = new JsonObject();
			item.addProperty("stageId", stage.stageId());
			item.addProperty("providerId", stage.providerId());
			item.addProperty("expiresAt", stage.expiresAt().toString());
			result.add(item);
		}
		return Response.ok(result.toString(), MediaType.APPLICATION_JSON_TYPE)
				.header("Cache-Control", "no-store")
				.header("Pragma", "no-cache")
				.build();
	}

	@POST
	@Path(OidcWebLinkConfiguration.CONFIRM_PATH)
	@Consumes(MediaType.APPLICATION_JSON)
	public Response confirm(@Context HttpServletRequest request, @Context HttpHeaders headers, JsonObject body) {
		return confirm(request.getCookies(), request, headers, body);
	}

	Response confirm(Cookie[] cookies, HttpServletRequest request, HttpHeaders headers, JsonObject body) {
		validateSameOrigin(headers);
		if (body == null || body.size() != 2 || !isString(body, "stageId") || !isBoolean(body, "confirm")
				|| !body.get("confirm").getAsBoolean())
			throw response(Response.Status.BAD_REQUEST);
		String stageId = body.get("stageId").getAsString();
		if (!TOKEN.matcher(stageId).matches())
			throw response(Response.Status.BAD_REQUEST);
		String cookieToken = cookieValue(cookies, this.configuration.confirmationCookieName(stageId));
		if (cookieToken == null)
			throw response(Response.Status.CONFLICT);
		OidcWebLinkSession currentSession = this.application.currentLinkSession(request, headers);
		StagedIdentity staged = this.transactions.takeStage(stageId, cookieToken, currentSession);
		if (staged == null || !this.clock.instant().isBefore(staged.expiresAt()))
			throw response(Response.Status.CONFLICT);
		try {
			this.application.confirmLink(request, headers, staged.initiatingSession(), staged.identity());
		} catch (RuntimeException e) {
			logger.info("oidc_link_confirmation_denied type={}", e.getClass().getSimpleName());
			return Response.status(Response.Status.CONFLICT)
					.cookie(this.configuration.confirmationCookie(stageId, "", true))
					.header("Cache-Control", "no-store")
					.build();
		}
		return Response.noContent()
			.cookie(this.configuration.confirmationCookie(stageId, "", true))
			.header("Cache-Control", "no-store")
			.header("Pragma", "no-cache")
			.build();
	}

	@GET
	@Path(OidcWebLinkConfiguration.BINDINGS_PATH)
	@Produces(MediaType.APPLICATION_JSON)
	public Response bindings(@Context HttpServletRequest request, @Context HttpHeaders headers) {
		validateSameOriginIfPresent(headers);
		JsonArray result = new JsonArray();
		for (OidcWebIdentityBinding binding : this.application.listLinkedIdentities(request, headers)) {
			JsonObject item = new JsonObject();
			item.addProperty("issuer", binding.issuer());
			item.addProperty("subject", binding.subject());
			result.add(item);
		}
		return Response.ok(result.toString(), MediaType.APPLICATION_JSON_TYPE)
				.header("Cache-Control", "no-store")
				.header("Pragma", "no-cache")
				.build();
	}

	@POST
	@Path(OidcWebLinkConfiguration.UNLINK_PATH)
	@Consumes(MediaType.APPLICATION_JSON)
	public Response unlink(@Context HttpServletRequest request, @Context HttpHeaders headers, JsonObject body) {
		validateSameOrigin(headers);
		if (body == null || body.size() != 3 || !isString(body, "issuer") || !isString(body, "subject")
				|| !isString(body, "password"))
			throw response(Response.Status.BAD_REQUEST);
		OidcWebIdentityBinding binding;
		try {
			binding = new OidcWebIdentityBinding(body.get("issuer").getAsString(), body.get("subject").getAsString());
		} catch (RuntimeException e) {
			throw response(Response.Status.BAD_REQUEST);
		}
		char[] password = body.get("password").getAsString().toCharArray();
		try {
			this.application.unlinkIdentity(request, headers, binding, password);
		} catch (RuntimeException e) {
			logger.info("oidc_link_unlink_denied type={}", e.getClass().getSimpleName());
			throw response(Response.Status.FORBIDDEN);
		} finally {
			Arrays.fill(password, '\0');
		}
		return Response.noContent()
			.header("Cache-Control", "no-store")
			.header("Pragma", "no-cache")
			.build();
	}

	private Response failedCallback(String binding, boolean consumed) {
		Response.ResponseBuilder response = Response.seeOther(this.configuration.confirmationUri())
				.header("Cache-Control", "no-store")
				.header("Pragma", "no-cache")
				.header("Referrer-Policy", "no-referrer")
				.header("X-Content-Type-Options", "nosniff");
		if (consumed && binding != null)
			response.cookie(this.configuration.transactionCookie(binding, true));
		return response.build();
	}

	private String transactionCookie(Cookie[] cookies, String binding) {
		if (binding == null)
			return null;
		return cookieValue(cookies, this.configuration.transactionCookieName(binding));
	}

	private static String cookieValue(Cookie[] cookies, String name) {
		if (cookies == null)
			return null;
		String value = null;
		for (Cookie cookie : cookies) {
			if (!name.equals(cookie.getName()))
				continue;
			if (value != null)
				return null;
			value = cookie.getValue();
		}
		return value;
	}

	private void validateSameOrigin(HttpHeaders headers) {
		List<String> authorization = headers.getRequestHeader(HttpHeaders.AUTHORIZATION);
		if (authorization != null)
			throw response(Response.Status.UNAUTHORIZED);
		List<String> origins = headers.getRequestHeader("Origin");
		if (origins == null || origins.size() != 1 || !sameOrigin(origins.getFirst()))
			throw response(Response.Status.FORBIDDEN);
		validateFetchSite(headers);
	}

	private void validateSameOriginIfPresent(HttpHeaders headers) {
		List<String> authorization = headers.getRequestHeader(HttpHeaders.AUTHORIZATION);
		if (authorization != null)
			throw response(Response.Status.UNAUTHORIZED);
		List<String> origins = headers.getRequestHeader("Origin");
		if (origins != null && (origins.size() != 1 || !sameOrigin(origins.getFirst())))
			throw response(Response.Status.FORBIDDEN);
		validateFetchSite(headers);
	}

	private void validateFetchSite(HttpHeaders headers) {
		List<String> fetchSite = headers.getRequestHeader("Sec-Fetch-Site");
		if (fetchSite != null && (fetchSite.size() != 1 || !"same-origin".equals(fetchSite.getFirst())))
			throw response(Response.Status.FORBIDDEN);
	}

	private boolean sameOrigin(String value) {
		try {
			URI supplied = URI.create(value);
			URI callback = this.configuration.callbackUri();
			return supplied.isAbsolute() && supplied.getHost() != null && supplied.getRawUserInfo() == null
					&& supplied.getRawPath().isEmpty() && supplied.getRawQuery() == null
					&& supplied.getRawFragment() == null && supplied.getScheme().equalsIgnoreCase(callback.getScheme())
					&& supplied.getHost().equalsIgnoreCase(callback.getHost())
					&& effectivePort(supplied) == effectivePort(callback);
		} catch (IllegalArgumentException | NullPointerException e) {
			return false;
		}
	}

	private static int effectivePort(URI uri) {
		if (uri.getPort() >= 0)
			return uri.getPort();
		return "https".equalsIgnoreCase(uri.getScheme()) ? 443 : 80;
	}

	private static boolean isString(JsonObject body, String property) {
		return body.has(property) && body.get(property).isJsonPrimitive()
				&& body.getAsJsonPrimitive(property).isString();
	}

	private static boolean isBoolean(JsonObject body, String property) {
		return body.has(property) && body.get(property).isJsonPrimitive()
				&& body.getAsJsonPrimitive(property).isBoolean();
	}

	private static boolean validCallbackParameters(MultivaluedMap<String, String> parameters) {
		for (Map.Entry<String, List<String>> entry : parameters.entrySet()) {
			if (entry.getValue() == null || entry.getValue().size() != 1)
				return false;
		}
		String state = single(parameters, "state");
		if (state == null || state.isBlank())
			return false;
		boolean hasError = parameters.containsKey("error");
		boolean hasCode = parameters.containsKey("code");
		if (hasError == hasCode)
			return false;
		String value = single(parameters, hasError ? "error" : "code");
		return value != null && !value.isBlank();
	}

	private static String single(MultivaluedMap<String, String> parameters, String name) {
		List<String> values = parameters.get(name);
		return values == null || values.size() != 1 ? null : values.getFirst();
	}

	private static boolean constantTimeEquals(String expected, String actual) {
		if (expected == null || actual == null || expected.length() != actual.length())
			return false;
		return MessageDigest.isEqual(expected.getBytes(StandardCharsets.US_ASCII),
				actual.getBytes(StandardCharsets.US_ASCII));
	}

	private static WebApplicationException response(Response.Status status) {
		return new WebApplicationException(Response.status(status).build());
	}
}