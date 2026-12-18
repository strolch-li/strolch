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

package li.strolch.rest.helper;

import jakarta.servlet.http.Cookie;
import jakarta.servlet.http.HttpServletRequest;
import li.strolch.rest.RestfulStrolchComponent;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.Enumeration;

import static li.strolch.utils.helper.StringHelper.isEmpty;
import static li.strolch.utils.helper.StringHelper.normalizeLength;

public class ServletRequestHelper {

	private static final Logger logger = LoggerFactory.getLogger(ServletRequestHelper.class);

	private static final int PADDING = 30;
	private static final int PADDING_SHORT = 27;

	public static void logRequest(HttpServletRequest request) {
		if (!RestfulStrolchComponent.getInstance().isRestLogging())
			return;

		try {
			StringBuilder sb = new StringBuilder();
			sb
					.append("\n")
					.append(pad("REQUEST URL:"))
					.append(request.getMethod())
					.append(" ")
					.append(request.getRequestURL())
					.append("\n");
			sb
					.append(pad("REQUEST:"))
					.append(request.getMethod())
					.append(" ")
					.append(request.getRequestURI())
					.append("\n");

			sb.append(pad("QUERY:")).append(queryForLog(request.getQueryString())).append("\n");

			String from = request.getRemoteAddr();
			sb.append(pad("REMOTE:")).append(from);
			if (!from.equals(request.getRemoteHost()))
				sb.append("/").append(request.getRemoteHost());
			sb.append(":").append(request.getRemotePort()).append("\n");

			Enumeration<String> headerNames = request.getHeaderNames();
			if (!headerNames.hasMoreElements()) {
				sb.append("HEADERS: (none)!\n");
			} else {
				sb.append("HEADERS: \n");
				while (headerNames.hasMoreElements()) {
					String headerName = headerNames.nextElement();
					String headerValue = isSensitiveHeader(headerName) ? "***" : request.getHeader(headerName);
					sb.append("  ").append(padShort(headerName)).append(" = ").append(headerValue).append("\n");
				}
			}

			Cookie[] cookies = request.getCookies();
			if (cookies == null) {
				sb.append("COOKIES: (none)!\n");
			} else {
				sb.append("COOKIES: \n");
				for (Cookie cookie : cookies) {
					sb
							.append("  ")
							.append(padShort(cookie.getName()))
							.append(" = ").append(cookieValueForLog(cookie))
							.append("\n");
				}
			}

			sb.append(pad("AuthType:")).append(string(request.getAuthType())).append("\n");
			sb.append(pad("User-Principal:")).append(string(request.getUserPrincipal())).append("\n");
			sb.append(pad("Remote User:")).append(string(request.getRemoteUser())).append("\n");
			sb.append(pad("Requested SessionID:")).append(sessionIdForLog(request.getRequestedSessionId()))
					.append("\n");
			sb.append(pad("Protocol:")).append(string(request.getProtocol())).append("\n");
			sb.append(pad("RequestId:")).append(string(request.getRequestId())).append("\n");
			sb.append(pad("DispatcherType:")).append(string(request.getDispatcherType())).append("\n");
			sb.append(pad("CharacterEncoding:")).append(string(request.getCharacterEncoding())).append("\n");
			sb.append(pad("ContentType:")).append(string(request.getContentType())).append("\n");
			sb.append(pad("ContentLength:")).append(request.getContentLengthLong()).append("\n");

			logger.info(sb.toString());
		} catch (Exception e) {
			logger.error("Failed to log request", e);
		}
	}

	private static String pad(String string) {
		return normalizeLength(string, PADDING, false, ' ');
	}

	private static String padShort(String string) {
		return normalizeLength(string, PADDING_SHORT, false, ' ');
	}

	public static boolean isSensitiveHeader(String name) {
		String lower = name.toLowerCase(java.util.Locale.ROOT);
		return lower.equals("authorization") || lower.equals("proxy-authorization") || lower.equals("cookie")
				|| lower.equals("set-cookie") || lower.equals("referer") || lower.contains("api-key")
				|| lower.contains("token") || lower.contains("secret") || lower.contains("password")
				|| lower.contains("state") || lower.contains("nonce") || lower.contains("verifier")
				|| lower.contains("code") || lower.contains("auth")
				|| lower.contains("credential");
	}

	static String queryForLog(String query) {
		return isEmpty(query) ? "(none)" : "(redacted)";
	}

	static String cookieValueForLog(Cookie cookie) {
		return "***";
	}

	static String sessionIdForLog(String sessionId) {
		return isEmpty(sessionId) ? "(none)" : "***";
	}

	private static String string(String string) {
		return isEmpty(string) ? "(none)" : string;
	}

	private static String string(Enum<?> e) {
		return e == null ? "(none)" : e.name();
	}

	private static String string(Object o) {
		return o == null ? "(none)" : o.toString();
	}
}
