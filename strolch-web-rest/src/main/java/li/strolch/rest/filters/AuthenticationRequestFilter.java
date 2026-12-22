/*
 * Copyright (c) 2015-2025 Robert von Burg <eitch@eitchnet.ch>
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
package li.strolch.rest.filters;

import com.google.gson.JsonObject;
import jakarta.annotation.Priority;
import jakarta.ws.rs.Priorities;
import jakarta.ws.rs.container.ContainerRequestContext;
import jakarta.ws.rs.container.ContainerRequestFilter;
import jakarta.ws.rs.core.Cookie;
import jakarta.ws.rs.core.HttpHeaders;
import jakarta.ws.rs.core.MediaType;
import jakarta.ws.rs.core.Response;
import jakarta.ws.rs.ext.Provider;
import li.strolch.agent.api.RealmHandler;
import li.strolch.agent.api.StrolchAgent;
import li.strolch.agent.api.StrolchRealm;
import li.strolch.exception.StrolchAccessDeniedException;
import li.strolch.exception.StrolchNotAuthenticatedException;
import li.strolch.handler.audits.AuditHandler;
import li.strolch.privilege.base.AccessDeniedException;
import li.strolch.privilege.base.InvalidCredentialsException;
import li.strolch.privilege.model.Certificate;
import li.strolch.privilege.model.CertificateThreadLocal;
import li.strolch.privilege.model.Usage;
import li.strolch.rest.RestfulStrolchComponent;
import li.strolch.rest.StrolchRestfulConstants;
import li.strolch.rest.helper.ServletRequestHelper;
import li.strolch.runtime.sessions.StrolchSessionHandler;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.nio.charset.StandardCharsets;
import java.util.*;

import static jakarta.ws.rs.core.HttpHeaders.*;
import static java.lang.String.join;
import static li.strolch.model.Tags.Json.*;
import static li.strolch.privilege.base.PrivilegeConstants.SESSION_ID_PREFIX;
import static li.strolch.rest.StrolchRestfulConstants.*;
import static li.strolch.utils.helper.ExceptionHelper.getRootCause;
import static li.strolch.utils.helper.StringHelper.*;
import static org.glassfish.jersey.http.HttpHeaders.*;

/**
 * This authentication request filter secures any requests to a Strolch server, by verifying that the request contains
 * either the cookie {@link StrolchRestfulConstants#STROLCH_AUTHORIZATION} containing the authorization token, or the
 * header {@link HttpHeaders#AUTHORIZATION} with the authorization token as its value.
 *
 * <br>
 * <p>
 * Sub classes should override {@link #validateSession(ContainerRequestContext, String)} to add further validation.
 *
 * @author Reto Breitenmoser <reto.breitenmoser@atexxi.ch>
 * @author Robert von Burg <eitch@eitchnet.ch>
 */
@Provider
@Priority(Priorities.AUTHENTICATION)
public class AuthenticationRequestFilter implements ContainerRequestFilter {

	private static final Logger logger = LoggerFactory.getLogger(AuthenticationRequestFilter.class);
	public static final String PREFIX_BEARER = "Bearer ";
	public static final String PREFIX_BASIC = "Basic ";

	private Set<String> unsecuredPaths;

	protected RestfulStrolchComponent getRestful() {
		return RestfulStrolchComponent.getInstance();
	}

	protected StrolchSessionHandler getSessionHandler() {
		return getRestful().getSessionHandler();
	}

	/**
	 * Defines the set of paths which are considered to be unsecured, i.e. can be requested without having logged in
	 * prior to the request
	 *
	 * @return the set of unsecured paths
	 */
	protected Set<String> getUnsecuredPaths() {
		Set<String> paths = new HashSet<>();
		paths.add("strolch/authentication");
		paths.add("strolch/authentication/sso");
		paths.add("strolch/oidc/login");
		paths.add("strolch/oidc/callback");
		paths.add("strolch/oidc/link/callback");
		paths.add("strolch/version");
		paths.add("strolch/languages");
		return paths;
	}

	/**
	 * Validates if the path for the given request is for an unsecured path, i.e. no authorization is required
	 *
	 * @param requestContext the request context
	 *
	 * @return true if the request context is for an unsecured path, false if not, meaning authorization must be
	 * validated
	 */
	protected boolean isUnsecuredPath(ContainerRequestContext requestContext) {

		// we have to allow OPTIONS for CORS
		if (requestContext.getMethod().equals("OPTIONS"))
			return true;

		List<String> matchedURIs = requestContext.getUriInfo().getMatchedURIs();

		// we allow unauthorized access to the authentication service
		if (this.unsecuredPaths == null)
			this.unsecuredPaths = getUnsecuredPaths();

		return matchedURIs.stream().anyMatch(s -> this.unsecuredPaths.contains(s));
	}

	@Override
	public void filter(ContainerRequestContext requestContext) {

		String remoteIp = (String) requestContext.getProperty(STROLCH_REMOTE_IP);

		try {

			Optional<Certificate> certificate;
			if (isUnsecuredPath(requestContext)) {
				certificate = setCertificateIfAvailable(requestContext, remoteIp);
			} else {
				certificate = validateSession(requestContext, remoteIp);
			}

			certificate.ifPresent(cert -> {
				CertificateThreadLocal.setCert(cert);
				writeAudit(requestContext, cert, remoteIp);
			});

		} catch (StrolchNotAuthenticatedException | InvalidCredentialsException e) {
			logger.error("Authentication error from {}: {}: {}", remoteIp, e.getClass().getSimpleName(),
					e.getMessage());
			requestContext.abortWith(Response
					.status(Response.Status.UNAUTHORIZED)
					.header(CONTENT_TYPE, MediaType.TEXT_PLAIN)
					.entity("User is not authenticated!")
					.build());
		} catch (StrolchAccessDeniedException | AccessDeniedException e) {
			logger.error("Access denied error from {}: {}: {}", remoteIp, e.getClass().getSimpleName(), e.getMessage());
			requestContext.abortWith(Response
					.status(Response.Status.UNAUTHORIZED)
					.header(CONTENT_TYPE, MediaType.TEXT_PLAIN)
					.entity("User is not authorized!")
					.build());
		} catch (Exception e) {
			logger.error("Session validation error from {}: {}: {}", remoteIp, e.getClass().getSimpleName(),
					e.getMessage());
			requestContext.abortWith(Response
					.status(Response.Status.INTERNAL_SERVER_ERROR)
					.header(CONTENT_TYPE, MediaType.TEXT_PLAIN)
					.entity("User cannot access the resource.")
					.build());
		}
	}

	private static final Set<String> skippedHeaders = Set.of(AUTHORIZATION.toLowerCase(), USER_AGENT.toLowerCase(),
			HOST.toLowerCase(), ACCEPT_ENCODING.toLowerCase(), ACCEPT_LANGUAGE.toLowerCase(), COOKIE.toLowerCase(),
			ORIGIN.toLowerCase(), REFERER.toLowerCase(), CONTENT_LENGTH.toLowerCase(), CACHE_CONTROL.toLowerCase(),
			CONNECTION.toLowerCase(), "upgrade-insecure-requests", "dnt", "priority");

	private static void writeAudit(ContainerRequestContext requestContext, Certificate cert, String remoteIp) {
		StrolchAgent agent = RestfulStrolchComponent.getInstance().getAgent();
		StrolchRealm realm = agent.getComponent(RealmHandler.class).getRealm(cert.getRealmOrDefault());
		if (!realm.isAuditTrailEnabled())
			return;

		String _url = requestContext.getUriInfo().getPath();

		if (_url.startsWith("strolch/authentication/")) {
			String extractedUrl = _url.substring("strolch/authentication/".length());

			// Check if URL ends with an SHA-256 checksum
			if (extractedUrl.length() == 64 && extractedUrl.matches("[a-fA-F0-9]{64}"))
				_url = "strolch/authentication/xxx";
		}

		String url = _url;

		String method = requestContext.getMethod();

		JsonObject headers = new JsonObject();
		requestContext.getHeaders().forEach((key, value) -> {
			if (skippedHeaders.contains(key.toLowerCase()))
				return;
			if (key.toLowerCase().startsWith("sec-"))
				return;
			if (ServletRequestHelper.isSensitiveHeader(key))
				headers.addProperty(key, "***");
			else
				headers.addProperty(key, join(", ", value));
		});
		JsonObject additionalData = new JsonObject();
		additionalData.addProperty(METHOD, method);
		additionalData.addProperty(URL, url);
		additionalData.addProperty(REMOTE_IP, remoteIp);
		if (!headers.isEmpty())
			additionalData.add(HEADERS, headers);
		agent
				.getComponentO(AuditHandler.class)
				.ifPresent(handler -> handler.writeAuditForApiCallAsync(cert, url, method, additionalData));
	}

	protected Optional<Certificate> setCertificateIfAvailable(ContainerRequestContext requestContext, String remoteIp) {
		StrolchSessionHandler sessionHandler = getSessionHandler();

		String sessionId = trimOrEmpty(requestContext.getHeaderString(AUTHORIZATION));
		if (isNotEmpty(sessionId)) {
			if (sessionId.startsWith(PREFIX_BASIC)) {
				if (getRestful().isBasicAuthEnabled())
					return authenticateBasic(requestContext, sessionId, remoteIp);
				return Optional.empty();
			}
			if (sessionId.startsWith(PREFIX_BEARER))
				return authenticateBearer(requestContext, sessionId, remoteIp);
			if (sessionId.contains(":") && isUuid(sessionId.split(":", 2)[0]))
				return validateCertificate(requestContext, sessionId, remoteIp);
			if (sessionId.startsWith(SESSION_ID_PREFIX))
				return validateCertificate(requestContext, sessionId, remoteIp);
			if (sessionHandler.isSessionKnown(sessionId)) {
				return validateCertificate(requestContext, sessionId, remoteIp);
			} else {
				logger.error("Unknown session by authorization header from {}. ignoring!", remoteIp);
				return Optional.empty();
			}
		}

		sessionId = getSessionIdFromCookie(requestContext);
		if (isEmpty(sessionId))
			return Optional.empty();

		if (sessionHandler.isSessionKnown(sessionId))
			return validateCertificate(requestContext, sessionId, remoteIp);

		logger.debug("Unknown session by cookie from {}. ignoring!", remoteIp);
		return Optional.empty();
	}

	/**
	 * Validate the given request context by checking for the authorization cookie or header and then verifying a
	 * session exists and is valid with the given authoriation token
	 *
	 * <br>
	 * <p>
	 * Sub classes should override this method and first call super. If the return value is non-null, then further
	 * validation can be performed
	 *
	 * @param requestContext the request context for the secured path
	 * @param remoteIp       the remote IP
	 *
	 * @return the certificate for the validated session, or null, of the request is aborted to no missing or invalid
	 * authorization token
	 */
	protected Optional<Certificate> validateSession(ContainerRequestContext requestContext, String remoteIp) {
		String authorization = trimOrEmpty(requestContext.getHeaderString(AUTHORIZATION));
		if (authorization.isEmpty())
			return validateCookie(requestContext, remoteIp);
		if (authorization.startsWith(PREFIX_BASIC))
			return authenticateBasic(requestContext, authorization, remoteIp);
		if (authorization.startsWith(PREFIX_BEARER))
			return authenticateBearer(requestContext, authorization, remoteIp);
		return validateCertificate(requestContext, authorization, remoteIp);
	}

	protected String getSessionIdFromCookie(ContainerRequestContext requestContext) {
		Cookie cookie = requestContext.getCookies().get(STROLCH_AUTHORIZATION);
		if (cookie == null)
			return "";

		String sessionId = cookie.getValue();
		if (sessionId == null)
			return "";

		return sessionId.trim();
	}

	protected Optional<Certificate> validateCookie(ContainerRequestContext requestContext, String remoteIp) {
		String sessionId = getSessionIdFromCookie(requestContext);
		if (isEmpty(sessionId)) {
			logger.error("No Authorization header or cookie on request to URL {} from {}",
					requestContext.getUriInfo().getPath(), remoteIp);
			requestContext.abortWith(Response
					.status(Response.Status.UNAUTHORIZED)
					.header(CONTENT_TYPE, MediaType.TEXT_PLAIN)
					.entity("Missing Authorization!")
					.build());
			return Optional.empty();
		}

		return validateCertificate(requestContext, sessionId, remoteIp);
	}

	protected Optional<Certificate> authenticateBasic(ContainerRequestContext requestContext, String authorization,
			String remoteIp) {

		if (!getRestful().isBasicAuthEnabled()) {
			logger.error("Basic Auth is not available for URL {} from {}", requestContext.getUriInfo().getPath(),
					remoteIp);
			requestContext.abortWith(Response
					.status(Response.Status.FORBIDDEN)
					.header(CONTENT_TYPE, MediaType.TEXT_PLAIN)
					.entity("Basic Auth not available")
					.build());
			return Optional.empty();
		}

		String basicAuth = authorization.substring(PREFIX_BASIC.length());
		basicAuth = new String(Base64.getDecoder().decode(basicAuth.getBytes()), StandardCharsets.UTF_8);
		int index = basicAuth.indexOf(":");
		if (index == -1) {
			logger.error("Invalid Basic Authorization, as no ':' found from {}", remoteIp);
			requestContext.abortWith(Response
					.status(Response.Status.BAD_REQUEST)
					.header(CONTENT_TYPE, MediaType.TEXT_PLAIN)
					.entity("Invalid Basic Authorization!")
					.build());
			return Optional.empty();
		}

		String username = basicAuth.substring(0, index);
		String password = basicAuth.substring(index + 1);
		StrolchSessionHandler sessionHandler = getSessionHandler();

		String pat = extractPersonalAccessToken(username, password);
		Certificate certificate;
		if (pat != null) {
			logger.debug("Performing basic auth with personal access token for user/token {} from {}", username,
					remoteIp);
			certificate = sessionHandler.authenticatePersonalAccessToken(pat, remoteIp);
		} else {
			logger.debug("Performing basic auth for user {} from {}", username, remoteIp);
			certificate = sessionHandler.authenticate(username, password.toCharArray(), remoteIp, Usage.SINGLE, false);
		}

		requestContext.setProperty(STROLCH_CERTIFICATE, certificate);
		requestContext.setProperty(STROLCH_REQUEST_SOURCE, remoteIp);

		return Optional.ofNullable(certificate);
	}

	protected String extractPersonalAccessToken(String username, String password) {
		if (isNotEmpty(password) && password.contains(":")) {
			String[] parts = password.split(":", 2);
			if (isUuid(parts[0]))
				return password;
		}
		if (isUuid(username) && isNotEmpty(password)) {
			return username + ":" + password.split(":", 2)[0];
		}
		if (isNotEmpty(username) && username.contains(":")) {
			String[] parts = username.split(":", 2);
			if (isUuid(parts[0]))
				return username;
		}
		return null;
	}

	protected Optional<Certificate> authenticateBearer(ContainerRequestContext requestContext, String authorization,
			String remoteIp) {
		String token = authorization.substring(PREFIX_BEARER.length()).trim();
		if (token.isEmpty()) {
			logger.error("Bearer token is empty on request to URL {} from {}", requestContext.getUriInfo().getPath(),
					remoteIp);
			requestContext.abortWith(Response
					.status(Response.Status.UNAUTHORIZED)
					.header(CONTENT_TYPE, MediaType.TEXT_PLAIN)
					.entity("Missing Bearer Token!")
					.build());
			return Optional.empty();
		}

		return validateCertificate(requestContext, token, remoteIp);
	}

	protected Optional<Certificate> validateCertificate(ContainerRequestContext requestContext, String sessionId,
			String remoteIp) {
		StrolchSessionHandler sessionHandler = getSessionHandler();

		boolean isPersonalAccessTokenCandidate = false;
		if (sessionId.contains(":")) {
			String[] parts = sessionId.split(":", 2);
			isPersonalAccessTokenCandidate = isUuid(parts[0]);
		}

		boolean isPersonalAccessToken = false;
		Certificate certificate;
		try {
			isPersonalAccessToken = isPersonalAccessTokenCandidate;
			if (isPersonalAccessToken) {
				certificate = sessionHandler.authenticatePersonalAccessToken(sessionId, remoteIp);
			} else {
				certificate = sessionHandler.validate(sessionId, remoteIp);
			}
		} catch (Exception e) {
			String cause = getRootCause(e).getMessage();
			if (isPersonalAccessToken) {
				logger.error("Failed authenticating with PAT from {}: {}", remoteIp, cause);
			} else if (sessionId.contains(":")) {
				logger.error("Ignoring invalid session with colon from {}: {}", remoteIp, cause);
			} else {
				logger.error("Ignoring unknown session from {}: {}", remoteIp, cause);
			}
			requestContext.abortWith(Response
					.status(Response.Status.UNAUTHORIZED)
					.header(CONTENT_TYPE, MediaType.TEXT_PLAIN)
					.entity("User is not authenticated!")
					.build());
			return Optional.empty();
		}

		if (certificate.getUsage() == Usage.SET_PASSWORD) {
			String allowedPwUrl = ("strolch/privilege/users/" + certificate.getUserId() + "/password").toLowerCase();
			if (requestContext
					.getUriInfo()
					.getMatchedURIs()
					.stream()
					.noneMatch(s -> s.toLowerCase().equals(allowedPwUrl))) {
				requestContext.abortWith(Response
						.status(Response.Status.FORBIDDEN)
						.header(CONTENT_TYPE, MediaType.TEXT_PLAIN)
						.entity("Can only set password!")
						.build());
				return Optional.empty();
			}
		}

		requestContext.setProperty(STROLCH_CERTIFICATE, certificate);
		requestContext.setProperty(STROLCH_REQUEST_SOURCE, remoteIp);
		return Optional.of(certificate);
	}
}
