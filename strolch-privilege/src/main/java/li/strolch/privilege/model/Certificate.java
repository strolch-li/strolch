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
package li.strolch.privilege.model;

import li.strolch.privilege.base.PrivilegeConstants;
import li.strolch.privilege.handler.PrivilegeHandler;
import li.strolch.privilege.model.internal.PasswordCrypt;
import li.strolch.privilege.model.internal.User;
import li.strolch.utils.dbc.DBC;
import li.strolch.utils.helper.StringHelper;

import java.time.ZonedDateTime;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

import static li.strolch.privilege.base.PrivilegeConstants.*;
import static li.strolch.utils.helper.StringHelper.isNotEmpty;

/**
 * The {@link Certificate} is the object a client keeps when accessing a Privilege enabled system. This object is the
 * instance which is always used when performing an access and is returned when a user performs a login through
 * {@link PrivilegeHandler#authenticate(String, char[], boolean)}
 *
 * @author Robert von Burg <eitch@eitchnet.ch>
 */
public final class Certificate implements Comparable<Certificate> {

	private final Usage usage;
	private final String sessionId;
	private final String userId;
	private final long authorizationVersion;
	private final String username;
	private final String firstname;
	private final String lastname;
	private final UserState userState;
	private final PasswordCrypt authTokenCrypt;
	private final String authToken;
	private final String source;
	private final ZonedDateTime loginTime;
	private final boolean keepAlive;

	private final Set<String> userGroups;
	private final Set<String> userRoles;
	private final Map<String, String> properties;

	private Locale locale;
	private ZonedDateTime lastAccess;

	/**
	 * Default constructor initializing with all information needed for this certificate
	 *
	 * <p>
	 * Note, both the authentication token and password are secure fields which are generated on login and only known
	 * by the {@link PrivilegeHandler}
	 * </p>
	 *
	 * @param usage          the usage allowed for this certificate
	 * @param sessionId      the users session id
	 * @param userId         the users unique id
	 * @param username       the users login name
	 * @param firstName      the users first name
	 * @param lastName       the users last name
	 * @param userState      the user state
	 * @param authTokenCrypt the hashed authentication token
	 * @param authToken      the plaintext authentication token (transient, only available on initial creation)
	 * @param source         the source of the session
	 * @param loginTime      the login time
	 * @param keepAlive      whether keep alive is enabled
	 * @param locale         the users {@link Locale}
	 * @param userGroups     the user's groups
	 * @param userRoles      the user's roles
	 * @param properties     a {@link Map} containing string value pairs of properties for the logged in user.
	 */
	public Certificate(Usage usage, String sessionId, String userId, String username, String firstName, String lastName,
			UserState userState, PasswordCrypt authTokenCrypt, String authToken, String source, ZonedDateTime loginTime,
			boolean keepAlive, Locale locale, Set<String> userGroups, Set<String> userRoles,
			Map<String, String> properties) {
		this(usage, sessionId, userId, username, firstName, lastName, userState, authTokenCrypt, authToken, source,
				loginTime, keepAlive, locale, userGroups, userRoles, properties, 0);
	}

	public Certificate(Usage usage, String sessionId, String userId, String username, String firstName, String lastName,
			UserState userState, PasswordCrypt authTokenCrypt, String authToken, String source, ZonedDateTime loginTime,
			boolean keepAlive, Locale locale, Set<String> userGroups, Set<String> userRoles,
			Map<String, String> properties, long authorizationVersion) {

		DBC.PRE.assertNotEmpty("sessionId must not be empty", sessionId);
		DBC.PRE.assertNotEmpty("userId must not be empty", userId);
		DBC.PRE.assertNotEmpty("username must not be empty", username);
		DBC.PRE.assertNotNull("authTokenCrypt must not be null", authTokenCrypt);
		DBC.PRE.assertNotNull("userState must not be empty", userState);
		DBC.PRE.assertNotNull("usage must not be empty", usage);
		DBC.PRE.assertNotNull("source must not be null", source);

		this.usage = usage;
		this.sessionId = sessionId;
		this.userId = userId;
		if (authorizationVersion < 0)
			throw new IllegalArgumentException("authorizationVersion must not be negative");
		this.authorizationVersion = authorizationVersion;
		this.username = username;
		this.firstname = firstName;
		this.lastname = lastName;
		this.userState = userState;
		this.authTokenCrypt = authTokenCrypt;
		this.authToken = authToken;
		this.source = source;
		this.loginTime = loginTime;
		this.keepAlive = keepAlive;

		// if no locale is given, set default
		if (locale == null)
			this.locale = Locale.getDefault();
		else
			this.locale = locale;

		if (properties == null)
			this.properties = Map.of();
		else
			this.properties = Map.copyOf(properties);

		this.userGroups = Set.copyOf(userGroups);
		this.userRoles = Set.copyOf(userRoles);
		this.lastAccess = ZonedDateTime.now();
	}

	public Certificate(Usage usage, String sessionId, String userId, String username, String firstName, String lastName,
			UserState userState, PasswordCrypt authTokenCrypt, String source, ZonedDateTime loginTime,
			boolean keepAlive, Locale locale, Set<String> userGroups, Set<String> userRoles,
			Map<String, String> properties) {
		this(usage, sessionId, userId, username, firstName, lastName, userState, authTokenCrypt, null, source,
				loginTime, keepAlive, locale, userGroups, userRoles, properties);
	}

	public boolean isSystemUser() {
		return this.userState.isSystem();
	}

	public boolean isRemoteUser() {
		return this.userState.isRemote();
	}

	public boolean isNormalEnabledUser() {
		return this.userState.isNormalEnabledUser();
	}

	public Usage getUsage() {
		return this.usage;
	}

	public Set<String> getUserGroups() {
		return this.userGroups;
	}

	public Set<String> getUserRoles() {
		return this.userRoles;
	}

	/**
	 * Returns true if the user of this certificate has the given group
	 *
	 * @param group the group to check for
	 *
	 * @return true if the user of this certificate has the given group
	 */
	public boolean hasGroup(String group) {
		return this.userGroups.contains(group);
	}

	/**
	 * Returns true if the user of this certificate has the given role
	 *
	 * @param role the role to check for
	 *
	 * @return true if the user of this certificate has the given role
	 */
	public boolean hasRole(String role) {
		return this.userRoles.contains(role);
	}

	/**
	 * Returns the {@link User User's} property map. The map is immutable
	 *
	 * @return the properties
	 */
	public Map<String, String> getProperties() {
		return this.properties;
	}

	/**
	 * Returns the {@link User User's} property's key set. The set is immutable
	 *
	 * @return the set of property keys
	 */
	public Set<String> getPropertyKeySet() {
		return this.properties.keySet();
	}

	/**
	 * Returns the property with the given key
	 *
	 * @param key the key for which the property is to be returned
	 *
	 * @return the value of the property with the given key, or null if it does not exist
	 */
	public String getProperty(String key) {
		return this.properties.get(key);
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
	 * Returns the value of the property {@link PrivilegeConstants#REALM}
	 *
	 * @return the value of the property {@link PrivilegeConstants#REALM}
	 */
	public String getRealmOrDefault() {
		String realm = getProperty(REALM);
		return StringHelper.isEmpty(realm) ? DEFAULT_REALM : realm;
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

	public Locale getLocale() {
		return this.locale;
	}

	public void setLocale(Locale locale) {
		this.locale = locale;
	}

	public String getSessionId() {
		return this.sessionId;
	}

	public String getUsername() {
		return this.username;
	}

	public String getUserId() {
		return this.userId;
	}

	public long getAuthorizationVersion() {
		return this.authorizationVersion;
	}

	public String getFirstname() {
		return this.firstname;
	}

	public String getLastname() {
		return this.lastname;
	}

	public UserState getUserState() {
		return userState;
	}

	public ZonedDateTime getLoginTime() {
		return this.loginTime;
	}

	public boolean isKeepAlive() {
		return this.keepAlive;
	}

	public PasswordCrypt getAuthTokenCrypt() {
		return this.authTokenCrypt;
	}

	public String getAuthToken() {
		return this.authToken;
	}

	public String getSource() {
		return this.source;
	}

	public synchronized ZonedDateTime getLastAccess() {
		return this.lastAccess;
	}

	public synchronized void setLastAccess(ZonedDateTime lastAccess) {
		this.lastAccess = lastAccess;
	}

	@Override
	public String toString() {
		StringBuilder builder = new StringBuilder();
		builder.append("Certificate [sessionId=");
		builder.append(this.sessionId);
		builder.append(", username=");
		builder.append(this.username);

		if (isNotEmpty(this.firstname)) {
			builder.append(", firstname=");
			builder.append(this.firstname);
		}

		if (isNotEmpty(this.lastname)) {
			builder.append(", lastname=");
			builder.append(this.lastname);
		}

		builder.append(", source=");
		builder.append(this.source);

		builder.append(", locale=");
		builder.append(this.locale);

		builder.append("]");
		return builder.toString();
	}

	@Override
	public int hashCode() {
		final int prime = 31;
		int result = 1;
		result = prime * result + ((this.authTokenCrypt == null) ? 0 : this.authTokenCrypt.hashCode());
		result = prime * result + ((this.locale == null) ? 0 : this.locale.hashCode());
		result = prime * result + ((this.sessionId == null) ? 0 : this.sessionId.hashCode());
		result = prime * result + ((this.username == null) ? 0 : this.username.hashCode());
		return result;
	}

	@Override
	public boolean equals(Object obj) {
		if (this == obj)
			return true;
		if (obj == null)
			return false;
		if (!(obj instanceof Certificate other))
			return false;
		if (this.authTokenCrypt == null) {
			if (other.authTokenCrypt != null)
				return false;
		} else if (!this.authTokenCrypt.equals(other.authTokenCrypt))
			return false;
		if (this.sessionId == null) {
			if (other.sessionId != null)
				return false;
		} else if (!this.sessionId.equals(other.sessionId))
			return false;
		if (this.username == null) {
			return other.username == null;
		} else
			return this.username.equals(other.username);
	}

	@Override
	public int compareTo(Certificate o) {
		return this.username.compareTo(o.username);
	}
}
