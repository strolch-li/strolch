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

import li.strolch.privilege.model.Group;
import li.strolch.privilege.model.UserState;
import li.strolch.privilege.model.internal.ExternalIdentity;
import li.strolch.privilege.model.internal.User;

import java.util.Collection;
import java.util.HashSet;
import java.util.Set;
import java.util.function.Function;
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
				|| !candidate.getGroups().isEmpty() || !candidate.getLocalIdentityBindings().isEmpty()
				|| identity.blocked() || identity.roleOverride() != null
				|| !identity.mappedGroups().isEmpty() || !identity.mappedRoles().isEmpty())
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

	static User withEffectiveAccess(User existing, ExternalIdentity identity, Object groupLock,
			Function<String, Group> groupByName, Object roleLock, Predicate<String> roleExists,
			boolean incrementAuthorizationVersion) {
		Set<String> mappedGroups = identity.mappedGroups();
		Set<String> mappedRoles = identity.mappedRoles();
		Set<String> effectiveRoles = effectiveRoles(identity);
		Set<String> effectiveGroups = effectiveGroups(identity);
		Set<String> groupRoles = new HashSet<>();
		synchronized (groupLock) {
			for (String group : mappedGroups) {
				Group mappedGroup = groupByName.apply(group);
				if (mappedGroup == null)
					throw new IllegalArgumentException("Mapped external identity group does not exist: " + group);
				groupRoles.addAll(mappedGroup.roles());
			}
		}
		synchronized (roleLock) {
			Set<String> referencedRoles = new HashSet<>(mappedRoles);
			referencedRoles.addAll(effectiveRoles);
			referencedRoles.addAll(groupRoles);
			for (String role : referencedRoles) {
				if (!roleExists.test(role))
					throw new IllegalArgumentException("External identity mapping references an unknown role: " + role);
			}
		}

		User updated = existing.withExternalIdentity(identity).withGroups(effectiveGroups).withRoles(effectiveRoles);
		if (incrementAuthorizationVersion || !existing.getGroups().equals(effectiveGroups)
				|| !existing.getRoles().equals(effectiveRoles))
			updated = updated.withAuthorizationVersion(existing.getAuthorizationVersion() + 1);
		return updated;
	}

	static void validateEffectiveAccess(User user) {
		ExternalIdentity identity = user.getExternalIdentity();
		if (identity != null && (!user.getGroups().equals(effectiveGroups(identity))
				|| !user.getRoles().equals(effectiveRoles(identity))))
			throw new IllegalArgumentException("External identity access must use the dedicated mapping operations");
	}

	static Set<String> effectiveGroups(ExternalIdentity identity) {
		if (identity.blocked() || identity.roleOverride() != null)
			return Set.of();
		return identity.mappedGroups();
	}

	static Set<String> effectiveRoles(ExternalIdentity identity) {
		if (identity.blocked())
			return Set.of();
		return identity.roleOverride() != null ? identity.roleOverride() : identity.mappedRoles();
	}
}