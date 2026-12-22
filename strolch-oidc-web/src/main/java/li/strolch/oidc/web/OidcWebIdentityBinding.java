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

/** Public exact issuer/subject value used by the browser linking integration contract. */
public record OidcWebIdentityBinding(String issuer, String subject) {

	public OidcWebIdentityBinding {
		if (issuer == null || issuer.isBlank())
			throw new IllegalArgumentException("issuer must not be empty");
		if (subject == null || subject.isBlank())
			throw new IllegalArgumentException("subject must not be empty");
	}

	@Override
	public String toString() {
		return "OidcWebIdentityBinding[redacted]";
	}
}