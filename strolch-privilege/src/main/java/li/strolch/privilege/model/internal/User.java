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

import li.strolch.privilege.base.PrivilegeConstants;
import li.strolch.privilege.model.Group;
import li.strolch.privilege.model.UserRep;
import li.strolch.privilege.model.UserState;
import li.strolch.utils.dbc.DBC;

import java.util.HashMap;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

import static java.text.MessageFormat.format;
import static li.strolch.privilege.base.PrivilegeConstants.*;

/**
 * This class defines the actual login information for a given user which can be granted privileges. Every user is
 * granted a set of {@link Role}s and has a {@link UserState} including detail information like first name and lastname
 *
 * <p>
 * Note: This is an internal object which is not to be serialized or passed to clients, {@link UserRep}s are used for
 * that
 * </p>
 *
 * @param userId        the user's id
 * @param username      the user's login name
 * @param passwordCrypt the {@link PasswordCrypt} containing user's password information
 * @param firstname     the user's first name
 * @param lastname      the user's lastname
 * @param userState     the user's {@link UserState}
 * @param groups        the set of {@link Group}s assigned to this user
 * @param roles         the set of {@link Role}s assigned to this user
 * @param locale        the user's {@link Locale}
 * @param properties    a {@link Map} containing string value pairs of properties for this user
 * @param localIdentityBindings the exact external identity pairs linked to this local user
 *
 * @author Robert von Burg <eitch@eitchnet.ch>
 */
public record User(String userId, String username, PasswordCrypt passwordCrypt, String firstname, String lastname,
                   UserState userState, Set<String> groups, Set<String> roles, Locale locale,
                   Map<String, String> properties, boolean passwordChangeRequested, UserHistory history,
                   ExternalIdentity externalIdentity, long authorizationVersion,
                   Set<ExternalIdentityBinding> localIdentityBindings)
		implements Comparable<User> {

	public User(String userId, String username, PasswordCrypt passwordCrypt, String firstname, String lastname,
			UserState userState, Set<String> groups, Set<String> roles, Locale locale, Map<String, String> properties,
			boolean passwordChangeRequested, UserHistory history) {
		this(userId, username, passwordCrypt, firstname, lastname, userState, groups, roles, locale, properties,
				passwordChangeRequested, history, null, 0, Set.of());
	}

	public User(String userId, String username, PasswordCrypt passwordCrypt, String firstname, String lastname,
			UserState userState, Set<String> groups, Set<String> roles, Locale locale, Map<String, String> properties,
			boolean passwordChangeRequested, UserHistory history, ExternalIdentity externalIdentity,
			long authorizationVersion) {
		this(userId, username, passwordCrypt, firstname, lastname, userState, groups, roles, locale, properties,
				passwordChangeRequested, history, externalIdentity, authorizationVersion, Set.of());
	}

	public User(String userId, String username, PasswordCrypt passwordCrypt, String firstname, String lastname,
			UserState userState, Set<String> groups, Set<String> roles, Locale locale, Map<String, String> properties,
			boolean passwordChangeRequested, UserHistory history, ExternalIdentity externalIdentity,
			long authorizationVersion, Set<ExternalIdentityBinding> localIdentityBindings) {

		DBC.PRE.assertNotEmpty("username must not be empty", username);
		DBC.PRE.assertNotNull("userState must not be null", userState);
		DBC.PRE.assertNotNull("history must not be null", history);

		if (userState != UserState.SYSTEM) {
			DBC.PRE.assertNotEmpty("lastname must not be empty when not system user!", username);
			DBC.PRE.assertNotEmpty("firstname must not be empty when not system user!", firstname);
		}

		// passwordCrypt may be null, meaning not able to login
		// roles may be null, meaning not able to login and must be added later
		// locale may be null, meaning use system default
		// properties may be null, meaning no properties

		this.userId = userId;

		this.username = username;
		this.passwordCrypt = passwordCrypt;

		this.userState = userState;

		this.firstname = firstname;
		this.lastname = lastname;

		this.groups = groups == null ? Set.of() : Set.copyOf(groups);
		this.roles = roles == null ? Set.of() : Set.copyOf(roles);
		this.locale = locale == null ? Locale.getDefault() : locale;
		this.properties = properties == null ? Map.of() : Map.copyOf(properties);

		this.passwordChangeRequested = passwordChangeRequested;
		this.history = history;
		this.externalIdentity = externalIdentity;
		this.localIdentityBindings = localIdentityBindings == null ? Set.of() : Set.copyOf(localIdentityBindings);
		if (authorizationVersion < 0)
			throw new IllegalArgumentException("authorizationVersion must not be negative");
		this.authorizationVersion = authorizationVersion;
	}

	public String getUserId() {
		return this.userId;
	}

	public String getUsername() {
		return this.username;
	}

	/**
	 * Returns the {@link PasswordCrypt} for this user, null if not password set
	 *
	 * @return the {@link PasswordCrypt} for this user, null if not password set
	 */
	public PasswordCrypt getPasswordCrypt() {
		return this.passwordCrypt;
	}

	public String getFirstname() {
		return this.firstname;
	}

	public String getLastname() {
		return this.lastname;
	}

	public UserState getUserState() {
		return this.userState;
	}

	public Set<String> getGroups() {
		return this.groups;
	}

	public Set<String> getRoles() {
		return this.roles;
	}

	public boolean hasGroup(String group) {
		return this.groups.contains(group);
	}

	public boolean hasRole(String role) {
		return this.roles.contains(role);
	}

	public Locale getLocale() {
		return this.locale;
	}

	public boolean isPasswordChangeRequested() {
		return this.passwordChangeRequested;
	}

	public UserHistory getHistory() {
		return this.history;
	}

	public ExternalIdentity getExternalIdentity() {
		return this.externalIdentity;
	}

	public long getAuthorizationVersion() {
		return this.authorizationVersion;
	}

	public Set<ExternalIdentityBinding> getLocalIdentityBindings() {
		return this.localIdentityBindings;
	}

	/**
	 * Returns true if the history for this user is empty
	 *
	 * @return true if the history for this user is empty
	 */
	public boolean isHistoryEmpty() {
		return this.history.isEmpty();
	}

	/**
	 * Returns the property with the given key
	 *
	 * @param key the key for which the property is to be returned
	 *
	 * @return the property with the given key, or null if the property is not defined
	 */
	public String getProperty(String key) {
		return this.properties.get(key);
	}

	/**
	 * Returns the {@link Set} of keys of all properties
	 *
	 * @return the {@link Set} of keys of all properties
	 */
	public Set<String> getPropertyKeySet() {
		return this.properties.keySet();
	}

	/**
	 * Returns the map of properties
	 *
	 * @return the map of properties
	 */
	public Map<String, String> getProperties() {
		return this.properties;
	}

	/**
	 * Checks if the group has a property with the specified key.
	 *
	 * @param key the key of the property to check for
	 *
	 * @return true if the group has a property with the specified key, false otherwise
	 */
	public boolean hasProperty(String key) {
		return this.properties.containsKey(key);
	}

	/**
	 * Returns the value of the property {@link PrivilegeConstants#REALM}
	 *
	 * @return the value of the property {@link PrivilegeConstants#REALM}
	 */
	public String getRealm() {
		return getProperty(REALM);
	}

	/**
	 * Returns the value of the property {@link PrivilegeConstants#ORGANISATION}
	 *
	 * @return the value of the property {@link PrivilegeConstants#ORGANISATION}
	 */
	public String getOrganisation() {
		return getProperty(ORGANISATION);
	}

	/**
	 * Returns the value of the property {@link PrivilegeConstants#LOCATION}
	 *
	 * @return the value of the property {@link PrivilegeConstants#LOCATION}
	 */
	public String getLocation() {
		return getProperty(LOCATION);
	}

	/**
	 * Returns the value of the property {@link PrivilegeConstants#EMAIL}
	 *
	 * @return the value of the property {@link PrivilegeConstants#EMAIL}
	 */
	public String getEmail() {
		return getProperty(EMAIL);
	}

	/**
	 * @return a {@link UserRep} which is a representation of this object used to serialize and view on clients
	 */
	public UserRep asUserRep() {
		return new UserRep(this.userId, this.username, this.firstname, this.lastname, this.userState, this.groups,
				this.roles, this.locale, new HashMap<>(this.properties), this.history);
	}

	/**
	 * Returns a string representation of this object displaying its concrete type and its values
	 *
	 * @see java.lang.Object#toString()
	 */
	@Override
	public String toString() {
		return format(
				"User [userId={0}, username={1}, firstname={2}, lastname={3}, locale={4}, userState={5}, roles={6}, groups={7}]",
				this.userId, this.username, this.firstname, this.lastname, this.locale, this.userState, this.roles,
				this.groups);
	}

	@Override
	public int hashCode() {
		final int prime = 31;
		int result = 1;
		result = prime * result + ((this.userId == null) ? 0 : this.userId.hashCode());
		return result;
	}

	@Override
	public boolean equals(Object obj) {
		if (this == obj)
			return true;
		if (obj == null)
			return false;
		if (getClass() != obj.getClass())
			return false;
		User other = (User) obj;
		if (this.userId == null)
			return other.userId == null;
		return this.userId.equals(other.userId);
	}

	public User withHistory(UserHistory history) {
		return new User(this.userId, this.username, this.passwordCrypt, this.firstname, this.lastname, this.userState,
				this.groups, this.roles, this.locale, this.properties, this.passwordChangeRequested, history,
				this.externalIdentity, this.authorizationVersion, this.localIdentityBindings);
	}

	public User withUserId(String userId) {
		DBC.PRE.assertNotEmpty("New userId must not be empty", userId);
		DBC.PRE.assertEmpty(() -> "User " + this.username + " already has user ID " + this.userId, this.userId);
		return new User(userId, this.username, this.passwordCrypt, this.firstname, this.lastname, this.userState,
				this.groups, this.roles, this.locale, this.properties, this.passwordChangeRequested, this.history,
				this.externalIdentity, this.authorizationVersion, this.localIdentityBindings);
	}

	public User withAdditionalProperties(Map<String, String> properties) {
		DBC.PRE.assertNotNull("properties must not be null", properties);
		return new User(this.userId, this.username, this.passwordCrypt, this.firstname, this.lastname, this.userState,
				this.groups, this.roles, this.locale, mergeProperties(this.properties, properties),
				this.passwordChangeRequested, this.history, this.externalIdentity, this.authorizationVersion,
				this.localIdentityBindings);
	}

	public User withPasswordCrypt(PasswordCrypt newPasswordCrypt) {
		DBC.PRE.assertNotNull("newPasswordCrypt must not be null", newPasswordCrypt);
		return new User(this.userId, this.username, newPasswordCrypt, this.firstname, this.lastname, this.userState,
				this.groups, this.roles, this.locale, this.properties, this.passwordChangeRequested, this.history,
				this.externalIdentity, this.authorizationVersion, this.localIdentityBindings);
	}

	public User withExternalIdentity(ExternalIdentity externalIdentity) {
		if (this.externalIdentity != null && !this.externalIdentity.hasSameBinding(externalIdentity))
			throw new IllegalArgumentException("An external identity binding is immutable");
		return new User(this.userId, this.username, this.passwordCrypt, this.firstname, this.lastname, this.userState,
				this.groups, this.roles, this.locale, this.properties, this.passwordChangeRequested, this.history,
				externalIdentity, this.authorizationVersion, this.localIdentityBindings);
	}

	public User withLocalIdentityBindings(Set<ExternalIdentityBinding> localIdentityBindings) {
		DBC.PRE.assertNotNull("localIdentityBindings must not be null", localIdentityBindings);
		return new User(this.userId, this.username, this.passwordCrypt, this.firstname, this.lastname, this.userState,
				this.groups, this.roles, this.locale, this.properties, this.passwordChangeRequested, this.history,
				this.externalIdentity, this.authorizationVersion, localIdentityBindings);
	}

	public User withRoles(Set<String> roles) {
		DBC.PRE.assertNotNull("roles must not be null", roles);
		return new User(this.userId, this.username, this.passwordCrypt, this.firstname, this.lastname, this.userState,
				this.groups, Set.copyOf(roles), this.locale, this.properties, this.passwordChangeRequested,
				this.history, this.externalIdentity, this.authorizationVersion, this.localIdentityBindings);
	}

	public User withGroups(Set<String> groups) {
		DBC.PRE.assertNotNull("groups must not be null", groups);
		return new User(this.userId, this.username, this.passwordCrypt, this.firstname, this.lastname, this.userState,
				Set.copyOf(groups), this.roles, this.locale, this.properties, this.passwordChangeRequested, this.history,
				this.externalIdentity, this.authorizationVersion, this.localIdentityBindings);
	}

	public User withAuthorizationVersion(long authorizationVersion) {
		return new User(this.userId, this.username, this.passwordCrypt, this.firstname, this.lastname, this.userState,
				this.groups, this.roles, this.locale, this.properties, this.passwordChangeRequested, this.history,
				this.externalIdentity, authorizationVersion, this.localIdentityBindings);
	}

	private Map<String, String> mergeProperties(Map<String, String> properties, Map<String, String> properties1) {
		DBC.PRE.assertNotNull("properties must not be null", properties);
		DBC.PRE.assertNotNull("properties1 must not be null", properties1);
		Map<String, String> merged = new HashMap<>(properties);
		merged.putAll(properties1);
		return merged;
	}

	@Override
	public int compareTo(User o) {
		return this.username.compareTo(o.username);
	}
}
