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

import java.util.OptionalInt;

public final class OidcException extends Exception {

	private static final long serialVersionUID = 1L;
	private final Integer httpStatus;

	public OidcException(String message) {
		this(message, null, null);
	}

	public OidcException(String message, Throwable cause) {
		this(message, cause, null);
	}

	public OidcException(String message, Throwable cause, int httpStatus) {
		this(message, cause, Integer.valueOf(httpStatus));
	}

	private OidcException(String message, Throwable cause, Integer httpStatus) {
		super(message, cause);
		this.httpStatus = httpStatus;
	}

	public OptionalInt httpStatus() {
		return this.httpStatus == null ? OptionalInt.empty() : OptionalInt.of(this.httpStatus);
	}
}