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

import java.util.Set;

/**
 * The immutable issuer and subject binding for a verified external identity, together with local access controls.
 * A {@code null} role override means that policy-mapped groups and roles apply; an empty set is an explicit no-access
 * override.
 */
public record ExternalIdentity(String issuer, String subject, boolean blocked, Set<String> roleOverride,
		Set<String> mappedGroups, Set<String> mappedRoles) {

	public ExternalIdentity(String issuer, String subject, boolean blocked, Set<String> roleOverride) {
		this(issuer, subject, blocked, roleOverride, Set.of(), Set.of());
	}

	public ExternalIdentity(String issuer, String subject, boolean blocked, Set<String> roleOverride,
			Set<String> mappedRoles) {
		this(issuer, subject, blocked, roleOverride, Set.of(), mappedRoles);
	}

	public ExternalIdentity {
		DBC.PRE.assertNotEmpty("issuer must not be empty", issuer);
		DBC.PRE.assertNotEmpty("subject must not be empty", subject);
		if (roleOverride != null)
			roleOverride = Set.copyOf(roleOverride);
		mappedGroups = Set.copyOf(mappedGroups);
		mappedRoles = Set.copyOf(mappedRoles);
	}

	public boolean hasSameBinding(ExternalIdentity other) {
		return other != null && this.issuer.equals(other.issuer) && this.subject.equals(other.subject);
	}

	public ExternalIdentity withBlocked(boolean blocked) {
		return new ExternalIdentity(this.issuer, this.subject, blocked, this.roleOverride, this.mappedGroups,
				this.mappedRoles);
	}

	public ExternalIdentity withRoleOverride(Set<String> roleOverride) {
		return new ExternalIdentity(this.issuer, this.subject, this.blocked, roleOverride, this.mappedGroups,
				this.mappedRoles);
	}

	public ExternalIdentity withMappedGroups(Set<String> mappedGroups) {
		return new ExternalIdentity(this.issuer, this.subject, this.blocked, this.roleOverride, mappedGroups,
				this.mappedRoles);
	}

	public ExternalIdentity withMappedRoles(Set<String> mappedRoles) {
		return new ExternalIdentity(this.issuer, this.subject, this.blocked, this.roleOverride, this.mappedGroups,
				mappedRoles);
	}

	public ExternalIdentity clearRoleOverride() {
		return withRoleOverride(null);
	}
}