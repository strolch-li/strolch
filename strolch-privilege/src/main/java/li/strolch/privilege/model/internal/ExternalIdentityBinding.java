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
package li.strolch.privilege.model.internal;

import li.strolch.utils.dbc.DBC;

/**
 * The exact verified issuer and subject pair for a local account binding.
 */
public record ExternalIdentityBinding(String issuer, String subject) {

	public ExternalIdentityBinding {
		DBC.PRE.assertNotEmpty("issuer must not be empty", issuer);
		DBC.PRE.assertNotEmpty("subject must not be empty", subject);
	}

	@Override
	public String toString() {
		return "ExternalIdentityBinding[redacted]";
	}
}