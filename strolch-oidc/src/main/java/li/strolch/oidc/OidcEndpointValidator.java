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

import java.net.InetAddress;
import java.net.URI;
import java.net.UnknownHostException;
import java.util.Locale;

final class OidcEndpointValidator {

	private OidcEndpointValidator() {
	}

	static void validate(URI uri, boolean allowHttpLoopbackForDevelopment, String description) {
		if (uri == null || !uri.isAbsolute() || uri.getHost() == null || uri.getRawUserInfo() != null
				|| uri.getFragment() != null)
			throw new IllegalArgumentException("Invalid " + description + " URI");

		String scheme = uri.getScheme().toLowerCase(Locale.ROOT);
		if ("https".equals(scheme))
			return;
		if (!"http".equals(scheme) || !allowHttpLoopbackForDevelopment || !isLoopbackHost(uri.getHost()))
			throw new IllegalArgumentException(description + " must use HTTPS"
					+ (allowHttpLoopbackForDevelopment ? " or explicit loopback development HTTP" : ""));
	}

	static boolean isLoopbackHost(String host) {
		if ("localhost".equalsIgnoreCase(host))
			return true;
		String address = host;
		if (address.startsWith("[") && address.endsWith("]"))
			address = address.substring(1, address.length() - 1);
		if (!address.matches("[0-9.]+|[0-9a-fA-F:]+"))
			return false;
		try {
			return InetAddress.getByName(address).isLoopbackAddress();
		} catch (UnknownHostException e) {
			return false;
		}
	}
}