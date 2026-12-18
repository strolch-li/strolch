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

import java.time.Instant;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Date;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;

public final class VerifiedOidcIdentity {

	private final String issuer;
	private final String subject;
	private final Map<String, Object> claims;

	VerifiedOidcIdentity(String issuer, String subject, Map<String, Object> claims) {
		this.issuer = issuer;
		this.subject = subject;
		this.claims = freezeMap(claims);
	}

	public String issuer() {
		return this.issuer;
	}

	public String subject() {
		return this.subject;
	}

	public Map<String, Object> claims() {
		return this.claims;
	}

	public Optional<String> stringClaim(String name) {
		Object value = this.claims.get(name);
		return value instanceof String stringValue ? Optional.of(stringValue) : Optional.empty();
	}

	public Optional<List<String>> stringListClaim(String name) {
		Object value = this.claims.get(name);
		if (!(value instanceof List<?> values))
			return Optional.empty();
		List<String> result = new ArrayList<>(values.size());
		for (Object element : values) {
			if (!(element instanceof String stringValue))
				return Optional.empty();
			result.add(stringValue);
		}
		return Optional.of(List.copyOf(result));
	}

	private static Map<String, Object> freezeMap(Map<String, Object> source) {
		Map<String, Object> frozen = new LinkedHashMap<>();
		source.forEach((key, value) -> frozen.put(key, freeze(value)));
		return Collections.unmodifiableMap(frozen);
	}

	private static Object freeze(Object value) {
		if (value instanceof Map<?, ?> source) {
			Map<String, Object> frozen = new LinkedHashMap<>();
			source.forEach((key, nestedValue) -> {
				if (key instanceof String stringKey)
					frozen.put(stringKey, freeze(nestedValue));
			});
			return Collections.unmodifiableMap(frozen);
		}
		if (value instanceof List<?> source) {
			List<Object> frozen = new ArrayList<>(source.size());
			for (Object element : source)
				frozen.add(freeze(element));
			return Collections.unmodifiableList(frozen);
		}
		if (value instanceof Date date)
			return date.toInstant();
		if (value instanceof Instant)
			return value;
		return value;
	}
}