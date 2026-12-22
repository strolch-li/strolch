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

import li.strolch.privilege.base.AccessDeniedException;
import li.strolch.privilege.base.NotAuthenticatedException;
import li.strolch.privilege.base.PasswordStrengthException;
import li.strolch.privilege.base.PrivilegeException;
import li.strolch.privilege.model.*;
import li.strolch.privilege.model.internal.ExternalIdentity;
import li.strolch.privilege.model.internal.ExternalIdentityBinding;
import li.strolch.privilege.model.internal.Role;
import li.strolch.privilege.model.internal.User;
import li.strolch.privilege.policy.PrivilegePolicy;

import java.time.ZonedDateTime;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

/**
 * The {@link PrivilegeHandler} is the centrally exposed API for accessing the privilege library. It exposes all needed
 * methods to access Privilege data model objects, modify them and validate if users or roles have privileges to perform
 * an action
 *
 * @author Robert von Burg <eitch@eitchnet.ch>
 */
public interface PrivilegeHandler {

	/**
	 * Privilege "PrivilegeAction" which is used for privileges which are not further categorized e.g.
	 * {@link #PRIVILEGE_ACTION_PERSIST} and {@link #PRIVILEGE_ACTION_GET_POLICIES}
	 */
	String PRIVILEGE_ACTION = "PrivilegeAction";

	/**
	 * For Privilege "PrivilegeAction" value required to be able to persist changes if not exempted by auto persist or
	 * <code>allAllowed</code>
	 */
	String PRIVILEGE_ACTION_PERSIST = "Persist";

	/**
	 * For Privilege "PrivilegeAction" value required to be able to persist session if not exempted by
	 * <code>allAllowed</code>
	 */
	String PRIVILEGE_ACTION_PERSIST_SESSIONS = "PersistSessions";

	/**
	 * For Privilege "PrivilegeAction" value required to be able to reload changes if not exempted by
	 * <code>allAllowed</code>
	 */
	String PRIVILEGE_ACTION_RELOAD = "Reload";

	/**
	 * For Privilege "PrivilegeAction" value required to get currently configured policies if not
	 * <code>allAllowed</code>
	 */
	String PRIVILEGE_ACTION_GET_POLICIES = "GetPolicies";

	/**
	 * For Privilege "PrivilegeAction" value required to get all certificates if not <code>allAllowed</code>
	 */
	String PRIVILEGE_ACTION_GET_CERTIFICATES = "GetCertificates";

	///

	String PRIVILEGE_GET_ROLE = "PrivilegeGetRole";
	String PRIVILEGE_ADD_ROLE = "PrivilegeAddRole";
	String PRIVILEGE_REMOVE_ROLE = "PrivilegeRemoveRole";
	String PRIVILEGE_MODIFY_ROLE = "PrivilegeModifyRole";
	String PRIVILEGE_GET_GROUP = "PrivilegeGetGroup";
	String PRIVILEGE_ADD_GROUP = "PrivilegeAddGroup";
	String PRIVILEGE_REMOVE_GROUP = "PrivilegeRemoveGroup";
	String PRIVILEGE_MODIFY_GROUP = "PrivilegeModifyGroup";

	///

	String PRIVILEGE_GET_USER = "PrivilegeGetUser";
	String PRIVILEGE_GET_USER_PRIVILEGES = "PrivilegeGetUserPrivileges";
	String PRIVILEGE_GET_GROUP_PRIVILEGES = "PrivilegeGetGroupPrivileges";
	String PRIVILEGE_ADD_USER = "PrivilegeAddUser";
	String PRIVILEGE_REMOVE_USER = "PrivilegeRemoveUser";
	String PRIVILEGE_MODIFY_USER = "PrivilegeModifyUser";
	String PRIVILEGE_SET_USER_LOCALE = "PrivilegeSetUserLocale";
	String PRIVILEGE_SET_USER_STATE = "PrivilegeSetUserState";
	String PRIVILEGE_SET_USER_PASSWORD = "PrivilegeSetUserPassword";
	String PRIVILEGE_REQUIRE_PASSWORD_CHANGE = "RequirePasswordChange";
	String PRIVILEGE_PERSONAL_ACCESS_TOKEN = "PrivilegePersonalAccessToken";
	String PRIVILEGE_PERSONAL_ACCESS_TOKEN_USER = "PrivilegePersonalAccessTokenUser";

	///

	String PARAM_ALLOW_SESSION_REFRESH = "allowSessionRefresh";
	String PARAM_ALLOW_PASSWORD_RESET = "allowPasswordReset";
	String PARAM_DISALLOW_SOURCE_CHANGE = "disallowSourceChange";
	String PARAM_CASE_INSENSITIVE_USERNAME = "caseInsensitiveUsername";
	String PARAM_AUTO_PERSIST_ON_USER_CHANGES_DATA = "autoPersistOnUserChangesData";
	String PARAM_PERSIST_SESSIONS = "persistSessions";
	String PARAM_PERSIST_SESSIONS_PATH = "persistSessionsPath";
	String PARAM_PRIVILEGE_CONFLICT_RESOLUTION = "privilegeConflictResolution";

	/**
	 * Returns a {@link UserRep} for the given username
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param username    the name of the {@link UserRep} to return
	 *
	 * @return the {@link UserRep} for the given username, or null if it was not found
	 */
	UserRep getUser(Certificate certificate, String username);

	/**
	 * Returns a {@link UserRep} for the given user ID
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param userId      the ID of the {@link UserRep} to return
	 *
	 * @return the {@link UserRep} for the given user ID, or null if it was not found
	 */
	UserRep getUserById(Certificate certificate, String userId);

	/**
	 * Returns a {@link UserPrivileges} for the given username. This object contains all the privileges the user has
	 * assigned by its roles and groups
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param username    the name of the user
	 *
	 * @return the {@link UserPrivileges} for the given username
	 *
	 * @throws PrivilegeException if the certificate may not access the user, or the request user does not exist
	 */
	UserPrivileges getUserPrivileges(Certificate certificate, String username);

	/**
	 * Returns a {@link UserPrivileges} for the given user ID. This object contains all the privileges the user has
	 * assigned by its roles and groups
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param userId      the ID of the user
	 *
	 * @return the {@link UserPrivileges} for the given user ID
	 *
	 * @throws PrivilegeException if the certificate may not access the user, or the requested user does not exist
	 */
	UserPrivileges getUserPrivilegesById(Certificate certificate, String userId);

	/**
	 * Returns a {@link GroupPrivileges} for the given group name. This object contains all the privileges the group has
	 * assigned by its roles
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param group       the name of the group
	 *
	 * @return the {@link GroupPrivileges} for the given group name
	 *
	 * @throws PrivilegeException if the certificate may not access the user, or the request user does not exist
	 */
	GroupPrivileges getGroupPrivileges(Certificate certificate, String group);

	/**
	 * Returns a {@link RoleRep} for the given roleName
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param roleName    the name of the {@link RoleRep} to return
	 *
	 * @return the {@link RoleRep} for the given roleName, or null if it was not found
	 */
	RoleRep getRole(Certificate certificate, String roleName);

	/**
	 * Returns {@link Group} with the given name
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param groupName   the name of the group to return
	 *
	 * @return the {@link Group}
	 */
	Group getGroup(Certificate certificate, String groupName);

	/**
	 * Returns the map of {@link PrivilegePolicy} definitions
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 *
	 * @return the map of {@link PrivilegePolicy} definitions
	 */
	Map<String, String> getPolicyDefs(Certificate certificate);

	/**
	 * Returns the list of {@link Certificate Certificates}
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 *
	 * @return the list of {@link Certificate Certificates}
	 */
	List<Certificate> getCertificates(Certificate certificate);

	/**
	 * Returns all {@link RoleRep RoleReps}
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 *
	 * @return the list of {@link RoleRep RoleReps}
	 */
	List<RoleRep> getRoles(Certificate certificate);

	/**
	 * Returns all {@link Group Groups}
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 *
	 * @return the list of {@link Group Groups}
	 */
	List<Group> getGroups(Certificate certificate);

	/**
	 * Returns all {@link UserRep UserReps}
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 *
	 * @return the list of {@link UserRep UserReps}
	 */
	List<UserRep> getUsers(Certificate certificate);

	/**
	 * Returns the personal access tokens for the user of the given {@link Certificate}
	 *
	 * @param certificate the {@link Certificate} of the user
	 *
	 * @return the list of personal access tokens
	 */
	List<PersonalAccessTokenRep> getPersonalAccessTokens(Certificate certificate);

	/**
	 * Returns the personal access tokens for the given username. This requires the user to have the privilege to see
	 * other users' tokens.
	 *
	 * @param certificate the {@link Certificate} of the user
	 * @param username    the username of the user whose tokens should be returned
	 *
	 * @return the list of personal access tokens
	 */
	List<PersonalAccessTokenRep> getPersonalAccessTokens(Certificate certificate, String username);

	/**
	 * Creates a new personal access token for the given user. The new token's privileges are a snapshot of the user's
	 * *current* privileges at the time of creation, optionally filtered by the given roles and/or privileges. If both
	 * roles and privileges are null or empty, then all of the user's current privileges are assigned to the token.
	 *
	 * @param certificate the {@link Certificate} of the user performing the creation
	 * @param username    the username of the user for whom the token is created
	 * @param name        the name of the token
	 * @param validFrom   the date from which the token is valid
	 * @param validTo     the date until which the token is valid
	 * @param roles       the subset of roles for the token, or null if all roles should be used
	 * @param privileges  the subset of privileges for the token, or null if all privileges should be used
	 *
	 * @return the newly created personal access token
	 */
	String createPersonalAccessToken(Certificate certificate, String username, String name, ZonedDateTime validFrom,
			ZonedDateTime validTo, Set<String> roles, Set<String> privileges);

	/**
	 * Creates a new personal access token for the user of the given {@link Certificate}. The new token's privileges are
	 * a snapshot of the user's *current* privileges at the time of creation, optionally filtered by the given roles
	 * and/or privileges. If both roles and privileges are null or empty, then all of the user's current privileges are
	 * assigned to the token.
	 *
	 * @param certificate the {@link Certificate} of the user
	 * @param name        the name of the token
	 * @param validFrom   the date from which the token is valid
	 * @param validTo     the date until which the token is valid
	 * @param roles       the subset of roles for the token, or null if all roles should be used
	 * @param privileges  the subset of privileges for the token, or null if all privileges should be used
	 *
	 * @return the newly created personal access token
	 */
	default String createPersonalAccessToken(Certificate certificate, String name, ZonedDateTime validFrom,
			ZonedDateTime validTo, Set<String> roles, Set<String> privileges) {
		return createPersonalAccessToken(certificate, certificate.getUsername(), name, validFrom, validTo, roles,
				privileges);
	}

	/**
	 * Method to query {@link UserRep} which meet the criteria set in the given {@link UserRep}. Null fields mean the
	 * fields are irrelevant.
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param selectorRep the {@link UserRep} to use as criteria selection
	 *
	 * @return a list of {@link UserRep}s which fit the given criteria
	 */
	List<UserRep> queryUsers(Certificate certificate, UserRep selectorRep);

	/**
	 * Removes a personal access token.
	 *
	 * @param certificate the {@link Certificate} of the user
	 * @param tokenId     the id of the token to remove
	 */
	void removePersonalAccessToken(Certificate certificate, String tokenId);

	/**
	 * Removes the user with the given username
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param username    the username of the user to remove
	 *
	 * @return the {@link UserRep} of the user removed, or null if the user did not exist
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate
	 */
	UserRep removeUser(Certificate certificate, String username) throws PrivilegeException;

	/**
	 * Removes the user with the given username
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param userId      the user ID of the user to remove
	 *
	 * @return the {@link UserRep} of the user removed, or null if the user did not exist
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate
	 */
	UserRep removeUserById(Certificate certificate, String userId) throws PrivilegeException;

	/**
	 * Removes the role with the given roleName
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param roleName    the roleName of the role to remove
	 *
	 * @return the {@link RoleRep} of the role removed, or null if the role did not exist
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate or the role is still in use by a
	 *                               user
	 */
	RoleRep removeRole(Certificate certificate, String roleName) throws PrivilegeException;

	/**
	 * Removes the group with the given groupName
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param groupName   the groupName of the group to remove
	 *
	 * @return the {@link Group} of the group removed, or null if the group did not exist
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate or the group is still in use by a
	 *                               user
	 */
	Group removeGroup(Certificate certificate, String groupName) throws PrivilegeException;

	/**
	 * <p>
	 * Adds a new user with the information from this {@link UserRep}
	 * </p>
	 *
	 * <p>
	 * If the password given is null, then the user is created, but can not not login! Otherwise the password must meet
	 * the requirements of the implementation under {@link PrivilegeHandler#validatePassword(Locale, char[])}
	 * </p>
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param userRep     the {@link UserRep} containing the information to create the new {@link User}
	 * @param password    the password of the new user. If the password is null, then this is accepted but the user can
	 *                    not login, otherwise the password must be validated against
	 *                    {@link PrivilegeHandler#validatePassword(Locale, char[])}
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate or the user already exists
	 */
	UserRep addUser(Certificate certificate, UserRep userRep, char[] password) throws PrivilegeException;

	/**
	 * Allows the bulk adding or updating of users. If the user exists, the user's history and password is kept,
	 * otherwise the user is created without a password
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param userReps    the list of users to add or update
	 */
	void addOrUpdateUsers(Certificate certificate, List<UserRep> userReps) throws PrivilegeException;

	/**
	 * <p>
	 * Updates the fields for the user with the given user. All fields on the given {@link UserRep} which are non-null
	 * will be updated on the existing user. The username on the given {@link UserRep} must be set and correspond to an
	 * existing user.
	 * </p>
	 * <p>
	 * The following fields are considered updateable:
	 * <ul>
	 * <li>{@link UserRep#getFirstname()}</li>
	 * <li>{@link UserRep#getLastname()}</li>
	 * <li>{@link UserRep#getLocale()}</li>
	 * <li>{@link UserRep#getProperties()} - the existing properties will be replaced with the given properties</li>
	 * </ul>
	 *
	 * <p>
	 * Any other fields will be ignored
	 * </p>
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param userRep     the {@link UserRep} with the fields set to their new values
	 * @param password    the password of the new user. If the password is null, then this is accepted but the user can
	 *                    not login, otherwise the password must be validated against
	 *                    {@link PrivilegeHandler#validatePassword(Locale, char[])}
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate or if the user does not exist
	 */
	UserRep updateUser(Certificate certificate, UserRep userRep, char[] password) throws PrivilegeException;

	/**
	 * Adds a new role with the information from this {@link RoleRep}
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param roleRep     the {@link RoleRep} containing the information to create the new {@link Role}
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate or if the role already exists
	 */
	RoleRep addRole(Certificate certificate, RoleRep roleRep) throws PrivilegeException;

	/**
	 * Adds a new {@link Group}
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param group       the {@link Group} to add
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate or if the group already exists
	 */
	Group addGroup(Certificate certificate, Group group) throws PrivilegeException;

	/**
	 * Replaces the existing role with the information from this {@link RoleRep}
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param roleRep     the {@link RoleRep} containing the information to replace the existing {@link Role}
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate or if the role does not exist
	 */
	RoleRep replaceRole(Certificate certificate, RoleRep roleRep) throws PrivilegeException;

	/**
	 * Replaces the existing group with the given {@link Group}
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param group       the group to replace the existing group with
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate or if the group does not exist
	 */
	Group replaceGroup(Certificate certificate, Group group) throws PrivilegeException;

	/**
	 * <p>
	 * Changes the password for the {@link User} with the given username. If the password is null, then the {@link User}
	 * can not login anymore. Otherwise the password must meet the requirements of the implementation under
	 * {@link PrivilegeHandler#validatePassword(Locale, char[])}
	 * </p>
	 *
	 * <p>
	 * It should be possible for a user to change their own password
	 * </p>
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param username    the username of the {@link User} for which the password is to be changed
	 * @param password    the new password for this user. If the password is null, then the {@link User} can not login
	 *                    anymore. Otherwise the password must meet the requirements of the implementation under
	 *                    {@link PrivilegeHandler#validatePassword(Locale, char[])}
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate
	 */
	UserRep setUserPassword(Certificate certificate, String username, char[] password) throws PrivilegeException;

	/**
	 * <p>
	 * Changes the password for the {@link User} with the given user ID. If the password is null, then the {@link User}
	 * can not login anymore. Otherwise the password must meet the requirements of the implementation under
	 * {@link PrivilegeHandler#validatePassword(Locale, char[])}
	 * </p>
	 *
	 * <p>
	 * It should be possible for a user to change their own password
	 * </p>
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param userId      the user ID of the {@link User} for which the password is to be changed
	 * @param password    the new password for this user. If the password is null, then the {@link User} can not login
	 *                    anymore. Otherwise the password must meet the requirements of the implementation under
	 *                    {@link PrivilegeHandler#validatePassword(Locale, char[])}
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate
	 */
	UserRep setUserPasswordById(Certificate certificate, String userId, char[] password) throws PrivilegeException;

	/**
	 * <p>
	 * Requires the given user to change their password after next login
	 * </p>
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param username    the username of the {@link User} for which the password change is requested
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate
	 */
	UserRep requirePasswordChange(Certificate certificate, String username) throws PrivilegeException;

	/**
	 * <p>
	 * Requires the given user to change their password after next login
	 * </p>
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param userId      the user ID of the {@link User} for which the password change is requested
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate
	 */
	UserRep requirePasswordChangeById(Certificate certificate, String userId) throws PrivilegeException;

	/**
	 * Changes the {@link UserState} of the user
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param username    the username of the {@link User} for which the {@link UserState} is to be changed
	 * @param state       the new state for the user
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate
	 */
	UserRep setUserState(Certificate certificate, String username, UserState state) throws PrivilegeException;

	/**
	 * Changes the {@link UserState} of the user
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param userId      the user ID of the {@link User} for which the {@link UserState} is to be changed
	 * @param state       the new state for the user
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate
	 */
	UserRep setUserStateById(Certificate certificate, String userId, UserState state) throws PrivilegeException;

	/**
	 * Changes the {@link Locale} of the user
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param username    the username of the {@link User} for which the {@link Locale} is to be changed
	 * @param locale      the new {@link Locale} for the user
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate
	 */
	UserRep setUserLocale(Certificate certificate, String username, Locale locale) throws PrivilegeException;

	/**
	 * Changes the {@link Locale} of the user
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param userId      the user ID of the {@link User} for which the {@link Locale} is to be changed
	 * @param locale      the new {@link Locale} for the user
	 *
	 * @throws AccessDeniedException if the user for this certificate may not perform the action
	 * @throws PrivilegeException    if there is anything wrong with this certificate
	 */
	UserRep setUserLocaleById(Certificate certificate, String userId, Locale locale) throws PrivilegeException;

	/**
	 * Initiate a password reset challenge for the given username
	 *
	 * @param usage    the usage for which the challenge is requested
	 * @param username the username of the user to initiate the challenge for
	 */
	void initiateChallengeFor(Usage usage, String username);

	/**
	 * Initiate a password reset challenge for the given username
	 *
	 * @param usage    the usage for which the challenge is requested
	 * @param username the username of the user to initiate the challenge for
	 * @param source   the source of the challenge
	 */
	void initiateChallengeFor(Usage usage, String username, String source);

	/**
	 * Validate the response of a challenge for the given username
	 *
	 * @param username  the username of the user for which the challenge is to be validated
	 * @param challenge the challenge from the user
	 *
	 * @return certificate with which the user can access the system with the {@link Usage} set to the value from the
	 * initiated challenge
	 *
	 * @throws PrivilegeException if anything goes wrong
	 */
	Certificate validateChallenge(String username, String challenge) throws PrivilegeException;

	/**
	 * Validate the response of a challenge for the given username
	 *
	 * @param username  the username of the user for which the challenge is to be validated
	 * @param challenge the challenge from the user
	 * @param source    the source of the challenge validation
	 *
	 * @return certificate with which the user can access the system with the {@link Usage} set to the value from the
	 * initiated challenge
	 *
	 * @throws PrivilegeException if anything goes wrong
	 */
	Certificate validateChallenge(String username, String challenge, String source) throws PrivilegeException;

	/**
	 * Authenticates a user by validating that a {@link User} for the given username and password exist and then returns
	 * a {@link Certificate} with which this user may then perform actions
	 *
	 * @param username  the username of the {@link User} which is registered in the {@link PersistenceHandler}
	 * @param password  the password with which this user is to be authenticated. Null passwords are not accepted and
	 *                  they must meet the requirements of the {@link #validatePassword(Locale, char[])}-method
	 * @param keepAlive should this session be kept alive
	 *
	 * @return a {@link Certificate} with which this user may then perform actions
	 *
	 * @throws AccessDeniedException if the user credentials are not valid
	 */
	Certificate authenticate(String username, char[] password, boolean keepAlive) throws AccessDeniedException;

	/**
	 * Authenticates a user by validating that a {@link User} for the given username and password exist and then returns
	 * a {@link Certificate} with which this user may then perform actions
	 *
	 * @param username  the username of the {@link User} which is registered in the {@link PersistenceHandler}
	 * @param password  the password with which this user is to be authenticated. Null passwords are not accepted and
	 *                  they must meet the requirements of the {@link #validatePassword(Locale, char[])}-method
	 * @param source    the source of the authentication request, i.e. remote IP
	 * @param usage     the usage type for this authentication
	 * @param keepAlive should this session be kept alive
	 *
	 * @return a {@link Certificate} with which this user may then perform actions
	 *
	 * @throws AccessDeniedException if the user credentials are not valid
	 */
	Certificate authenticate(String username, char[] password, String source, Usage usage, boolean keepAlive)
			throws AccessDeniedException;

	/**
	 * Authenticates a user with a personal access token.
	 *
	 * @param token  the personal access token
	 * @param source the source from where the user is authenticating
	 *
	 * @return a {@link Certificate} if authentication was successful
	 *
	 * @throws AccessDeniedException if the token is invalid or expired
	 */
	Certificate authenticatePersonalAccessToken(String token, String source) throws AccessDeniedException;

	/**
	 * Authenticates a user on a remote Single Sign On service. This is implemented by the
	 *
	 * @param data      the data to perform the SSO
	 * @param keepAlive should this session be kept alive
	 *
	 * @return the {@link Certificate} for the user
	 *
	 * @throws PrivilegeException if something goes wrong with the SSO
	 */
	Certificate authenticateSingleSignOn(Object data, boolean keepAlive) throws PrivilegeException;

	/**
	 * Authenticates a user on a remote Single Sign On service. This is implemented by the
	 *
	 * @param data      the data to perform the SSO
	 * @param source    the source of the SSO authentication
	 * @param keepAlive may the certificate be kept alive
	 *
	 * @return the {@link Certificate} for the user
	 *
	 * @throws PrivilegeException if something goes wrong with the SSO
	 */
	Certificate authenticateSingleSignOn(Object data, String source, boolean keepAlive) throws PrivilegeException;

	/**
	 * Registers or resolves a user from an identity that has already been verified by a trusted external protocol
	 * adapter. This method does not issue a session or grant roles.
	 *
	 * @param candidate an unpersisted remote user with its exact issuer/subject binding and no roles
	 *
	 * @return the existing account for that binding, or a newly created pending account
	 */
	default User registerExternalIdentity(User candidate) {
		throw new UnsupportedOperationException("External identity registration is not supported");
	}

	/**
	 * Reauthenticates the local account represented by the certificate without creating another session. The password
	 * array is cleared before this method returns.
	 */
	default void reauthenticateLocalAccount(Certificate certificate, char[] password) throws PrivilegeException {
		throw new UnsupportedOperationException("Local account reauthentication is not supported");
	}

	/**
	 * Returns the exact external identity bindings owned by the local account represented by the certificate.
	 */
	default List<ExternalIdentityBinding> getLocalIdentityBindings(Certificate certificate) throws PrivilegeException {
		throw new UnsupportedOperationException("Local external identity linking is not supported");
	}

	/**
	 * Links an identity that has already been verified by the trusted server-side provider flow to the account
	 * represented by the certificate. Callers must never accept the binding directly from an untrusted browser request.
	 */
	default User linkLocalIdentity(Certificate certificate, ExternalIdentityBinding binding) throws PrivilegeException {
		throw new UnsupportedOperationException("Local external identity linking is not supported");
	}

	/**
	 * Unlinks one of the local account's identities after fresh local-password confirmation.
	 */
	default User unlinkLocalIdentity(Certificate certificate, ExternalIdentityBinding binding, char[] password)
			throws PrivilegeException {
		throw new UnsupportedOperationException("Local external identity unlinking is not supported");
	}

	/**
	 * Releases an inactive identity reservation after validating the actor's user-modification privilege. Implementations
	 * must audit this recovery operation.
	 */
	default String releaseLocalIdentityReservation(Certificate certificate, ExternalIdentityBinding binding)
			throws PrivilegeException {
		throw new UnsupportedOperationException("External identity reservation recovery is not supported");
	}

	/**
	 * Authenticates a currently linked local account by the exact verified issuer and subject pair, using the account's
	 * current local state and privileges rather than provider-mapped grants.
	 */
	default Certificate authenticateLinkedIdentity(ExternalIdentityBinding binding, String source, boolean keepAlive)
			throws PrivilegeException {
		throw new UnsupportedOperationException("Linked external identity authentication is not supported");
	}

	/**
	 * Updates a linked external identity's local block and manual-role-override state and invalidates its sessions. The
	 * issuer/subject binding cannot be changed through this method.
	 *
	 * @param userId           immutable Strolch user ID
	 * @param externalIdentity updated local controls for the same external identity
	 *
	 * @return the updated user
	 */
	default User updateExternalIdentity(String userId, ExternalIdentity externalIdentity) {
		throw new UnsupportedOperationException("External identity updates are not supported");
	}

	/**
	 * Lists externally linked users visible to the certificate under the normal user-read privilege policy.
	 */
	default List<User> getExternalIdentities(Certificate certificate) throws PrivilegeException {
		throw new UnsupportedOperationException("External identity administration is not supported");
	}

	/**
	 * Returns one externally linked user if visible under the normal user-read privilege policy, or {@code null} if the
	 * ID does not identify an external user.
	 */
	default User getExternalIdentity(Certificate certificate, String userId) throws PrivilegeException {
		throw new UnsupportedOperationException("External identity administration is not supported");
	}

	/**
	 * Updates local controls for an externally linked user after applying the normal user-modification privilege
	 * policy. Identity bindings cannot be changed.
	 */
	default User updateExternalIdentity(Certificate certificate, String userId, ExternalIdentity externalIdentity)
			throws PrivilegeException {
		throw new UnsupportedOperationException("External identity administration is not supported");
	}

	/**
	 * Checks the expected authorization version under the same user lock as the update.
	 *
	 * @throws java.util.ConcurrentModificationException if the identity changed since it was read
	 */
	default User updateExternalIdentity(Certificate certificate, String userId, ExternalIdentity externalIdentity,
			long expectedVersion) throws PrivilegeException {
		throw new UnsupportedOperationException("Versioned external identity administration is not supported");
	}

	/**
	 * Issues a session for a registered external identity using the supplied application-mapped roles and preserving
	 * previously persisted mapped groups. For both group and role mappings, prefer the overload which accepts both sets.
	 * Local block and role-override controls are applied atomically and changes to effective access invalidate existing
	 * sessions.
	 *
	 * @param userId      immutable Strolch user ID returned by {@link #registerExternalIdentity(User)}
	 * @param mappedRoles roles derived by the application from verified provider attributes, may be empty
	 * @param source      the source of the authentication request
	 * @param keepAlive   whether the session may be refreshed
	 *
	 * @return the certificate of the new session
	 *
	 * @throws li.strolch.privilege.base.ExternalIdentityPendingException if the identity has no effective access
	 * @throws AccessDeniedException                                      if the identity is blocked or unknown
	 */
	default Certificate authenticateExternalIdentity(String userId, Set<String> mappedRoles, String source,
			boolean keepAlive) throws AccessDeniedException {
		throw new UnsupportedOperationException("External identity authentication is not supported");
	}

	/**
	 * Issues a session for a registered external identity with groups and roles derived from verified provider claims.
	 * Local block and role-override controls are applied atomically by the persistence backend.
	 *
	 * @param userId       immutable Strolch user ID returned by {@link #registerExternalIdentity(User)}
	 * @param mappedGroups Strolch groups derived from verified provider attributes, may be empty
	 * @param mappedRoles  roles derived from verified provider attributes, may be empty
	 * @param source       the source of the authentication request
	 * @param keepAlive    whether the session may be refreshed
	 *
	 * @return the certificate of the new session
	 *
	 * @throws li.strolch.privilege.base.ExternalIdentityPendingException if the identity has no effective access
	 * @throws AccessDeniedException                                      if the identity is blocked or unknown
	 */
	default Certificate authenticateExternalIdentity(String userId, Set<String> mappedGroups, Set<String> mappedRoles,
			String source, boolean keepAlive) throws AccessDeniedException {
		throw new UnsupportedOperationException("External identity group mapping is not supported");
	}

	/**
	 * Refreshes the given certificate's session with a new session, i.e. a new certificate
	 *
	 * @param certificate the certificate for which to perform a refresh
	 * @param source      the source of the refresh request
	 *
	 * @return a {@link Certificate} with which this user may then perform actions
	 *
	 * @throws AccessDeniedException if the certificate is now valid, or refreshing is not allowed
	 */
	Certificate refresh(Certificate certificate, String source) throws AccessDeniedException;

	/**
	 * Return true if refreshing sessions is allowed
	 *
	 * @return true if refreshing sessions is allowed
	 */
	boolean isRefreshAllowed();

	/**
	 * Return true if resetting the password is allowed
	 *
	 * @return true if resetting the password is allowed
	 */
	boolean isPasswordResetAllowed();

	/**
	 * Returns true if automatic persistence of privilege-model changes is enabled
	 *
	 * @return true if automatic persistence is enabled
	 */
	boolean isPersistOnUserDataChanged();

	/**
	 * Invalidates the session for the given {@link Certificate}, effectively logging out the user who was authenticated
	 * with the credentials associated to the given {@link Certificate}
	 *
	 * @param certificate the {@link Certificate} for which the session is to be invalidated
	 *
	 * @return true if the session was still valid and is now invalidated, false otherwise
	 */
	boolean invalidate(Certificate certificate);

	/**
	 * Checks if the given {@link Certificate} is valid. This means that the certificate is for a valid session and that
	 * the user exists for the certificate. This method checks if the {@link Certificate} has been tampered with
	 * <p>
	 * Returns the {@link PrivilegeContext} for the given {@link Certificate}. The {@link PrivilegeContext} is an
	 * encapsulated state of a user's privileges so that for the duration of a user's call, the user can perform their
	 * actions and do not need to access the {@link PrivilegeHandler} anymore
	 *
	 * @param certificate the {@link Certificate} to check
	 *
	 * @return the {@link PrivilegeContext} for the given {@link Certificate}
	 *
	 * @throws PrivilegeException        if there is anything wrong with this certificate
	 * @throws NotAuthenticatedException if the certificate has expired
	 */
	PrivilegeContext validate(Certificate certificate) throws PrivilegeException;

	/**
	 * Checks if the given {@link PrivilegeContext} is valid. This means that the privilege context is for a valid
	 * system user session and that the user exists for the certificate. This method checks if the {@link Certificate}
	 * has been tampered with
	 *
	 * @param ctx the {@link PrivilegeContext} to check
	 *
	 * @throws PrivilegeException        if there is anything wrong with this privilege context
	 * @throws NotAuthenticatedException if the privilege context has expired
	 */
	void validateSystemSession(PrivilegeContext ctx) throws PrivilegeException;

	/**
	 * Checks if the given {@link Certificate} is valid. This means that the certificate is for a valid session and that
	 * the user exists for the certificate. This method checks if the {@link Certificate} has been tampered with
	 * <p>
	 * Returns the {@link PrivilegeContext} for the given {@link Certificate}. The {@link PrivilegeContext} is an
	 * encapsulated state of a user's privileges so that for the duration of a user's call, the user can perform their
	 * actions and do not need to access the {@link PrivilegeHandler} anymore
	 *
	 * @param certificate the {@link Certificate} to check
	 * @param source      the source, e.g. remote IP for this validation request
	 *
	 * @return the {@link PrivilegeContext} for the given {@link Certificate}
	 *
	 * @throws PrivilegeException        if there is anything wrong with this certificate
	 * @throws NotAuthenticatedException if the certificate has expired
	 */
	PrivilegeContext validate(Certificate certificate, String source) throws PrivilegeException;

	/**
	 * Checks if the session for the given authentication token is valid.
	 *
	 * @param authToken the authentication token (sessionId:tokenValue)
	 *
	 * @return the {@link PrivilegeContext} for the session
	 *
	 * @throws PrivilegeException        if there is anything wrong with this token
	 * @throws NotAuthenticatedException if the session has expired or does not exist
	 */
	PrivilegeContext validate(String authToken) throws PrivilegeException;

	/**
	 * Checks if the session for the given authentication token is valid and from the given source.
	 *
	 * @param authToken the authentication token (sessionId:tokenValue)
	 * @param source    the source of the request
	 *
	 * @return the {@link PrivilegeContext} for the session
	 *
	 * @throws PrivilegeException        if there is anything wrong with this token
	 * @throws NotAuthenticatedException if the session has expired or does not exist
	 */
	PrivilegeContext validate(String authToken, String source) throws PrivilegeException;

	/**
	 * @see li.strolch.privilege.handler.PasswordStrengthHandler#validateStrength(char[])
	 */
	void validatePassword(Locale locale, char[] password) throws PasswordStrengthException;

	/**
	 * Starts the privilege handler, starting any threads and services which might be needed
	 */
	void start();

	/**
	 * Stops the privilege handler, starting any threads and services which might be needed
	 */
	void stop();

	/**
	 * <p>
	 * Informs this {@link PersistenceHandler} to reload the data from the backend
	 * </p>
	 *
	 * <b>Note:</b> It depends on the underlying {@link PersistenceHandler} implementation if data really is read
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param source      the source of the request
	 *
	 * @return true if the reload was successful, false if something went wrong
	 *
	 * @throws AccessDeniedException if the users of the given certificate does not have the privilege to perform this
	 *                               action
	 */
	boolean reload(Certificate certificate, String source);

	/**
	 * Explicitly persists pending changes to the privilege data model. Successful mutations may also be persisted
	 * automatically when automatic persistence is enabled.
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 *
	 * @return true if changes were persisted, false if no changes were persisted
	 *
	 * @throws AccessDeniedException if the users of the given certificate does not have the privilege to perform this
	 *                               action
	 */
	boolean persist(Certificate certificate) throws AccessDeniedException;

	/**
	 * Persists all currently active sessions
	 *
	 * @param certificate the {@link Certificate} of the user which has the privilege to perform this action
	 * @param source      the source of the request
	 *
	 * @return true if changes were persisted, false if not (i.e. not enabled)
	 *
	 * @throws AccessDeniedException if the users of the given certificate does not have the privilege to perform this
	 *                               action
	 */
	boolean persistSessions(Certificate certificate, String source) throws AccessDeniedException;

	/**
	 * Special method to perform work as a System user, meaning the given systemUsername corresponds to an account which
	 * has the state {@link UserState#SYSTEM} and this user must have privilege to perform the concrete implementation
	 * of the given {@link SystemAction} instance
	 *
	 * @param systemUsername the username of the system user to perform the action as
	 * @param action         the action to be performed as the system user
	 *
	 * @throws PrivilegeException if the user does not exist, or the system action is not allowed
	 * @throws Exception          if anything else goes wrong during execution
	 */
	void runAs(String systemUsername, SystemAction action) throws PrivilegeException, Exception;

	/**
	 * Special method to perform work as a System user, meaning the given systemUsername corresponds to an account which
	 * has the state {@link UserState#SYSTEM} and this user must have privilege to perform the concrete implementation
	 * of the given {@link SystemAction} instance
	 *
	 * @param systemUsername the username of the system user to perform the action as
	 * @param action         the action to be performed as the system user
	 *
	 * @return the action
	 *
	 * @throws PrivilegeException if the user does not exist, or the system action is not allowed
	 * @throws Exception          if anything else goes wrong during execution
	 */
	<T> T runWithResult(String systemUsername, SystemActionWithResult<T> action) throws PrivilegeException, Exception;

	/**
	 * Special method to open a {@link PrivilegeContext} as a System user, meaning the given systemUsername corresponds
	 * to an account which has the state {@link UserState#SYSTEM}. This is used in cases where a system user's
	 * {@link PrivilegeContext} should be open for a longer period of time, or where opening many
	 * {@link PrivilegeContext} is resource intensive e.g. on low power devices.
	 *
	 * @param systemUsername the username of the system user to perform the action as
	 *
	 * @return the action
	 *
	 * @throws PrivilegeException if the user does not exist, or the system action is not allowed
	 */
	PrivilegeContext openSystemUserContext(String systemUsername) throws PrivilegeException;

	/**
	 * Returns the configuration for this {@link PrivilegeHandler}
	 *
	 * @return the configuration as a Map
	 */
	Map<String, String> getParameterMap();

	/**
	 * Returns the {@link EncryptionHandler} instance
	 *
	 * @return the {@link EncryptionHandler} instance
	 */
	EncryptionHandler getEncryptionHandler() throws PrivilegeException;

	/**
	 * Returns the {@link PersistenceHandler}
	 *
	 * @return the {@link PersistenceHandler}
	 */
	PersistenceHandler getPersistenceHandler();

	/**
	 * Returns the {@link SingleSignOnHandler}
	 *
	 * @return the {@link SingleSignOnHandler}
	 */
	SingleSignOnHandler getSsoHandler();

	/**
	 * Returns the {@link UserChallengeHandler}
	 *
	 * @return the {@link UserChallengeHandler}
	 */
	UserChallengeHandler getUserChallengeHandler();
}
