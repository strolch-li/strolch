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

import li.strolch.privilege.model.Certificate;
import li.strolch.privilege.model.Group;
import li.strolch.privilege.model.Privilege;
import li.strolch.privilege.model.Restrictable;
import li.strolch.privilege.model.internal.ExternalIdentity;
import li.strolch.privilege.model.internal.ExternalIdentityBinding;
import li.strolch.privilege.model.internal.ExternalIdentityReservation;
import li.strolch.privilege.model.internal.PersonalAccessToken;
import li.strolch.privilege.model.internal.Role;
import li.strolch.privilege.model.internal.User;
import li.strolch.privilege.policy.PrivilegePolicy;
import li.strolch.privilege.xml.CertificateStubsSaxReader.CertificateStub;

import javax.xml.stream.XMLStreamException;
import java.io.IOException;
import java.time.ZonedDateTime;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * <p>
 * The {@link PersistenceHandler} takes care of retrieving and persisting model objects to the underlying database. This
 * database can be simple XML files, or an LDAP and so forth
 * </p>
 *
 * <p>
 * The {@link PersistenceHandler} also serves the special {@link PrivilegePolicy} objects. These policies are special
 * objects which implement an algorithm to define if an action is allowed on a {@link Restrictable} by a {@link Role}
 * and {@link Privilege}
 * </p>
 *
 * @author Robert von Burg <eitch@eitchnet.ch>
 */
public interface PersistenceHandler {

	/**
	 * Returns all currently known {@link User}s
	 *
	 * @return all currently known {@link User}s
	 */
	List<User> getAllUsers();

	/**
	 * Returns all currently known {@link Group}s
	 *
	 * @return all currently known {@link Group}s
	 */
	List<Group> getAllGroups();

	/**
	 * Returns all currently known {@link Role}s
	 *
	 * @return all currently known {@link Role}s
	 */
	List<Role> getAllRoles();

	/**
	 * Returns all currently known {@link PersonalAccessToken}s.
	 *
	 * @return a list of all currently known {@link PersonalAccessToken}s.
	 */
	List<PersonalAccessToken> getAllAccessTokens();

	/**
	 * Returns a {@link User} object from the underlying database
	 *
	 * @param username the username of the {@link User} object to return
	 *
	 * @return the {@link User} object, or null if it was not found
	 */
	User getUser(String username);

	/**
	 * Returns a {@link User} object from the underlying database
	 *
	 * @param userId the id of the {@link User} object to return
	 *
	 * @return the {@link User} object, or null if it was not found
	 */
	User getUserById(String userId);

	/**
	 * Resolves the exact issuer/subject binding or atomically creates a pending external user. Implementations which
	 * cannot guarantee uniqueness and atomicity must fail closed.
	 *
	 * @param candidate an unpersisted remote user with no roles and a verified external identity binding
	 *
	 * @return the existing user for the exact binding, or the newly persisted pending user
	 */
	default User createOrResolveExternalIdentity(User candidate) {
		throw new UnsupportedOperationException("External identity persistence is not supported by this backend");
	}

	/**
	 * Finds a local or REMOTE user by the exact verified issuer and subject pair.
	 */
	default User getUserByIdentityBinding(ExternalIdentityBinding binding) {
		throw new UnsupportedOperationException("External identity persistence is not supported by this backend");
	}

	/**
	 * Returns the durable owner reservation for an exact issuer and subject pair, if one exists.
	 */
	default ExternalIdentityReservation getIdentityReservation(ExternalIdentityBinding binding) {
		throw new UnsupportedOperationException("External identity persistence is not supported by this backend");
	}

	/**
	 * Adds an exact verified identity binding to a local user and advances its authorization version.
	 */
	default User linkLocalIdentity(String userId, ExternalIdentityBinding binding) {
		throw new UnsupportedOperationException("Local external identity linking is not supported by this backend");
	}

	/**
	 * Removes an exact local identity binding while retaining its owner reservation as a revocation tombstone.
	 */
	default User unlinkLocalIdentity(String userId, ExternalIdentityBinding binding) {
		throw new UnsupportedOperationException("Local external identity linking is not supported by this backend");
	}

	/**
	 * Releases an inactive identity reservation. Callers must provide privileged authorization and audit the recovery.
	 */
	default void releaseIdentityReservation(ExternalIdentityBinding binding, String expectedOwnerUserId) {
		throw new UnsupportedOperationException("External identity reservation recovery is not supported by this backend");
	}

	/**
	 * Updates local controls for an existing external identity without changing its issuer/subject binding.
	 *
	 * @param userId           the immutable Strolch user ID
	 * @param externalIdentity the updated block and nullable manual-role-override state
	 *
	 * @return the persisted user after the update
	 */
	default User updateExternalIdentity(String userId, ExternalIdentity externalIdentity) {
		throw new UnsupportedOperationException("External identity persistence is not supported by this backend");
	}

	/**
	 * Applies roles derived by the application from verified provider attributes to a registered external identity.
	 */
	default User applyExternalIdentityRoles(String userId, Set<String> mappedRoles) {
		throw new UnsupportedOperationException("External identity persistence is not supported by this backend");
	}

	/**
	 * Atomically computes and persists the effective groups and roles of an external identity. A blocked identity has no
	 * access; a manual role override replaces both mapped groups and mapped roles, otherwise the supplied mappings apply.
	 * The authorization version is incremented when effective access changes.
	 *
	 * @param userId       the immutable Strolch user ID
	 * @param mappedGroups the Strolch groups derived by the application from verified provider attributes
	 * @param mappedRoles  the roles derived by the application from verified provider attributes
	 *
	 * @return the persisted user with its effective groups and roles
	 */
	default User applyExternalIdentityAccess(String userId, Set<String> mappedGroups, Set<String> mappedRoles) {
		if (mappedGroups == null || mappedRoles == null)
			throw new IllegalArgumentException("Mapped groups and roles must not be null");
		User existing = getUserById(userId);
		if (existing == null || existing.getExternalIdentity() == null
				|| !existing.getExternalIdentity().mappedGroups().equals(mappedGroups))
			throw new UnsupportedOperationException("External identity group mapping is not supported by this backend");
		return applyExternalIdentityRoles(userId, mappedRoles);
	}

	/**
	 * Returns true if the user exists with the give name, false otherwise
	 *
	 * @param username the name of the user to check for
	 *
	 * @return true if the user exists with the give name, false otherwise
	 */
	boolean hasUser(String username);

	/**
	 * Returns a {@link Group} object from the underlying database
	 *
	 * @param groupName the name/id of the {@link Group} object to return
	 *
	 * @return the {@link Group} object, or null if it was not found
	 */
	Group getGroup(String groupName);

	/**
	 * Returns a {@link Role} object from the underlying database
	 *
	 * @param roleName the name/id of the {@link Role} object to return
	 *
	 * @return the {@link Role} object, or null if it was not found
	 */
	Role getRole(String roleName);

	/**
	 * Removes a {@link User} with the given user ID and returns the removed object if it existed
	 *
	 * @param userId the user ID of the {@link User} to remove
	 *
	 * @return the {@link User} removed, or null if it did not exist
	 */
	User removeUserById(String userId);

	/**
	 * Removes a {@link Group} with the given name and returns the removed object if it existed
	 *
	 * @param groupName the name of the {@link Group} to remove
	 *
	 * @return the {@link Group} removed, or null if it did not exist
	 */
	Group removeGroup(String groupName);

	/**
	 * Removes a {@link Role} with the given name and returns the removed object if it existed
	 *
	 * @param roleName the name of the {@link Role} to remove
	 *
	 * @return the {@link Role} removed, or null if it did not exist
	 */
	Role removeRole(String roleName);

	/**
	 * Adds a {@link User} object to the underlying database
	 *
	 * @param user the {@link User} object to add
	 */
	void addUser(User user);

	/**
	 * Replaces the existing {@link User} object in the underlying database
	 *
	 * @param user the {@link User} object to add
	 */
	void replaceUser(User user);

	/**
	 * Updates the dynamic state (e.g. {@link li.strolch.privilege.model.internal.UserHistory}) of an existing
	 * {@link User}.
	 *
	 * @param user the {@link User} containing updated state
	 *
	 * @return true if the user was found and updated, false otherwise
	 */
	boolean updateUserState(User user);

	/**
	 * Adds a {@link Role} object to the underlying database
	 *
	 * @param role the {@link Role} object to add
	 */
	void addRole(Role role);

	/**
	 * Replaces the {@link Role} object in the underlying database
	 *
	 * @param role the {@link User} object to add
	 */
	void replaceRole(Role role);

	/**
	 * Adds a {@link Group} object to the underlying database
	 *
	 * @param group the {@link Group} object to add
	 */
	void addGroup(Group group);

	/**
	 * Replaces the {@link Group} object in the underlying database
	 *
	 * @param group the {@link Group} object to add
	 */
	void replaceGroup(Group group);

	/**
	 * Returns a {@link PersonalAccessToken} object from the underlying database
	 *
	 * @param tokenId the id of the {@link PersonalAccessToken} object to return
	 *
	 * @return the {@link PersonalAccessToken} object, or null if it was not found
	 */
	PersonalAccessToken getAccessToken(String tokenId);

	/**
	 * Adds an {@link PersonalAccessToken} to the underlying database.
	 *
	 * @param accessToken the {@link PersonalAccessToken} to be added
	 */
	void addAccessToken(PersonalAccessToken accessToken);

	/**
	 * Removes an {@link PersonalAccessToken} from the underlying database.
	 *
	 * @param tokenId the id of the {@link PersonalAccessToken} to be removed
	 */
	PersonalAccessToken removeAccessToken(String tokenId);

	/**
	 * Updates the {@code lastUsed} timestamp of an existing {@link PersonalAccessToken}.
	 *
	 * @param tokenId  the id of the {@link PersonalAccessToken} to update
	 * @param lastUsed the new {@code lastUsed} timestamp
	 *
	 * @return true if the token was found and updated, false otherwise
	 */
	boolean updateAccessTokenLastUsed(String tokenId, ZonedDateTime lastUsed);

	/**
	 * Retrieves a list of access tokens associated with a specified user.
	 *
	 * @param username the name of the user whose access tokens are to be retrieved
	 *
	 * @return a list of access tokens associated with the specified user
	 */
	List<PersonalAccessToken> getAccessTokensForUser(String username);

	/**
	 * Returns all persisted session stubs from the underlying storage.
	 *
	 * @return a list of all persisted session stubs
	 */
	List<CertificateStub> getAllSessions();

	/**
	 * Adds a newly created session to storage.
	 *
	 * @param certificate the session certificate to persist
	 */
	void addSession(Certificate certificate);

	/**
	 * Updates an existing session's runtime state (e.g. lastAccess).
	 *
	 * @param certificate the session certificate to update
	 */
	void updateSession(Certificate certificate);

	/**
	 * Removes a persisted session by session ID.
	 *
	 * @param sessionId the session ID to remove
	 */
	void removeSession(String sessionId);

	/**
	 * Removes a persisted session.
	 *
	 * @param certificate the session certificate to remove
	 */
	default void removeSession(Certificate certificate) {
		removeSession(certificate.getSessionId());
	}

	/**
	 * Informs this {@link PersistenceHandler} to persist any changes which need to be saved
	 *
	 * @return true if changes were persisted successfully, false if nothing needed to be persisted
	 */
	boolean persist() throws XMLStreamException, IOException;

	/**
	 * Informs this {@link PersistenceHandler} to reload the data from the backend
	 *
	 * @return true if the reload was successful, false if something went wrong
	 */
	boolean reload();

	/**
	 * Initialize the concrete {@link PersistenceHandler}. The passed parameter map contains any configuration the
	 * concrete {@link PersistenceHandler} might need
	 *
	 * @param parameterMap a map containing configuration properties
	 */
	void initialize(Map<String, String> parameterMap);

	/**
	 * Returns the configuration for this {@link PersistenceHandler}
	 *
	 * @return the configuration as a Map
	 */
	Map<String, String> getParameterMap();

	/**
	 * Releases any backend resources held for the lifetime of this handler.
	 */
	default void close() {
	}
}
