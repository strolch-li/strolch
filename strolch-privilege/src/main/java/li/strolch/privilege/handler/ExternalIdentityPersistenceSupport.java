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
package li.strolch.privilege.handler;

import li.strolch.privilege.model.UserState;
import li.strolch.privilege.model.internal.ExternalIdentity;
import li.strolch.privilege.model.internal.User;

import java.util.Collection;
import java.util.Set;
import java.util.function.Predicate;

final class ExternalIdentityPersistenceSupport {

	private ExternalIdentityPersistenceSupport() {
	}

	static void validateNewCandidate(User candidate) {
		ExternalIdentity identity = candidate.getExternalIdentity();
		if (identity == null)
			throw new IllegalArgumentException("A new external identity must have an identity binding");
		if (candidate.getUserId() != null || candidate.getUserState() != UserState.REMOTE
				|| candidate.getPasswordCrypt() != null || !candidate.getRoles().isEmpty()
				|| !candidate.getGroups().isEmpty() || identity.blocked() || identity.roleOverride() != null
				|| !identity.mappedRoles().isEmpty())
			throw new IllegalArgumentException("A new external identity must be an unprivileged pending remote user");
	}

	static User findIdentity(Collection<User> users, String issuer, String subject) {
		return users.stream()
				.filter(user -> user.getExternalIdentity() != null)
				.filter(user -> user.getExternalIdentity().issuer().equals(issuer)
						&& user.getExternalIdentity().subject().equals(subject))
				.findFirst()
				.orElse(null);
	}

	static User withEffectiveRoles(User existing, ExternalIdentity identity, Object roleLock,
			Predicate<String> roleExists, boolean incrementAuthorizationVersion) {
		if (!existing.getGroups().isEmpty())
			throw new IllegalStateException("External identities must not have local groups");

		Set<String> effectiveRoles = effectiveRoles(identity);
		synchronized (roleLock) {
			for (String role : effectiveRoles) {
				if (!roleExists.test(role))
					throw new IllegalArgumentException("Effective external identity role does not exist: " + role);
			}
		}

		User updated = existing.withExternalIdentity(identity).withRoles(effectiveRoles);
		if (incrementAuthorizationVersion || !existing.getRoles().equals(effectiveRoles))
			updated = updated.withAuthorizationVersion(existing.getAuthorizationVersion() + 1);
		return updated;
	}

	static Set<String> effectiveRoles(ExternalIdentity identity) {
		if (identity.blocked())
			return Set.of();
		return identity.roleOverride() != null ? identity.roleOverride() : identity.mappedRoles();
	}
}