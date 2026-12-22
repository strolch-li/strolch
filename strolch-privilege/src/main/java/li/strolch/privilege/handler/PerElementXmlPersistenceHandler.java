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
package li.strolch.privilege.handler;

import li.strolch.privilege.base.PrivilegeException;
import li.strolch.privilege.model.Certificate;
import li.strolch.privilege.model.Group;
import li.strolch.privilege.model.Usage;
import li.strolch.privilege.model.UserState;
import li.strolch.privilege.model.internal.*;
import li.strolch.privilege.xml.*;
import li.strolch.privilege.xml.CertificateStubsSaxReader.CertificateStub;
import li.strolch.utils.dbc.DBC;
import li.strolch.utils.helper.FileHelper;
import li.strolch.utils.ThrowingConsumer;
import li.strolch.utils.helper.XmlHelper;
import li.strolch.utils.iso8601.ISO8601;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import javax.xml.stream.XMLStreamException;
import java.io.*;
import java.nio.channels.FileChannel;
import java.nio.channels.FileLock;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.FileAlreadyExistsException;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.nio.file.LinkOption;
import java.nio.file.attribute.PosixFilePermissions;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.time.ZonedDateTime;
import java.util.*;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.locks.ReentrantLock;

import static java.lang.Boolean.parseBoolean;
import static java.text.MessageFormat.format;
import static li.strolch.privilege.handler.PrivilegeHandler.PARAM_CASE_INSENSITIVE_USERNAME;
import static li.strolch.privilege.helper.XmlConstants.*;
import static li.strolch.utils.helper.FileHelper.writeAtomically;
import static li.strolch.utils.helper.StringHelper.formatMillisecondsDuration;
import static li.strolch.utils.helper.StringHelper.isEmpty;
import static li.strolch.utils.iso8601.ISO8601.EMPTY_VALUE_ZONED_DATE;

/**
 * {@link PersistenceHandler} implementation which stores each authorization entity (User, Role, Group,
 * PersonalAccessToken) as an individual XML file under a model directory, and dynamic runtime state (UserHistory, token
 * lastUsed) in separate per-element .properties state files under a state directory.
 *
 * @author Robert von Burg &lt;eitch@eitchnet.ch&gt;
 */
public class PerElementXmlPersistenceHandler implements PersistenceHandler {

	protected static final Logger logger = LoggerFactory.getLogger(PerElementXmlPersistenceHandler.class);
	public static final String TOKEN = "token";
	public static final String PROPERTIES_SUFFIX = ".properties";
	public static final String GROUP = "group";
	public static final String SESSION = "session";

	private final Map<String, User> usersByUsername;
	private final Map<String, User> usersById;
	private final Map<ExternalIdentityBinding, String> identityReservations;
	private final Map<String, Group> groups;
	private final Map<String, Role> roles;
	private final Map<String, PersonalAccessToken> tokens;

	private final ConcurrentHashMap<String, ReentrantLock> locks;
	private final List<XmlPersistenceSupport.StoreLock> monolithicStoreLocks;

	private Map<String, String> parameterMap;
	private boolean verbose;
	private boolean caseInsensitiveUsername;
	private boolean autoMigrateMonolithic;
	private boolean externalIdentitiesEnabled;
	private boolean migratingMonolithic;
	private volatile boolean storageFailed;
	private boolean closed;

	private File basePath;

	private File modelUsersDir;
	private File modelRolesDir;
	private File modelGroupsDir;
	private File modelTokensDir;
	private File identityReservationsFile;

	private File stateUsersDir;
	private File stateTokensDir;
	private File stateSessionsDir;

	private boolean persistSessions;
	private FileLock storeLock;
	private FileChannel storeLockChannel;
	private FileLock externalIdentityLock;
	private FileChannel externalIdentityLockChannel;
	private File externalIdentityLockFile;
	private File migrationStateFile;

	public PerElementXmlPersistenceHandler() {
		this.roles = new ConcurrentHashMap<>();
		this.groups = new ConcurrentHashMap<>();
		this.usersByUsername = new ConcurrentHashMap<>();
		this.usersById = new ConcurrentHashMap<>();
		this.identityReservations = new HashMap<>();
		this.tokens = new ConcurrentHashMap<>();
		this.locks = new ConcurrentHashMap<>();
		this.monolithicStoreLocks = new ArrayList<>();
	}

	@Override
	public Map<String, String> getParameterMap() {
		return this.parameterMap;
	}

	@Override
	public synchronized List<User> getAllUsers() {
		return new LinkedList<>(this.usersByUsername.values());
	}

	@Override
	public synchronized List<Group> getAllGroups() {
		return new LinkedList<>(this.groups.values());
	}

	@Override
	public synchronized List<Role> getAllRoles() {
		return new LinkedList<>(this.roles.values());
	}

	@Override
	public synchronized List<PersonalAccessToken> getAllAccessTokens() {
		return new LinkedList<>(this.tokens.values());
	}

	@Override
	public synchronized User getUser(String username) {
		assertStoreOpen();
		return this.usersByUsername.get(evaluateUsername(username));
	}

	@Override
	public synchronized User getUserById(String userId) {
		assertStoreOpen();
		return this.usersById.get(userId);
	}

	@Override
	public synchronized User getUserByIdentityBinding(ExternalIdentityBinding binding) {
		assertExternalIdentityStoreOpen();
		DBC.PRE.assertNotNull("binding must not be null", binding);
		return findUserByIdentityBinding(binding);
	}

	@Override
	public synchronized ExternalIdentityReservation getIdentityReservation(ExternalIdentityBinding binding) {
		assertExternalIdentityStoreOpen();
		DBC.PRE.assertNotNull("binding must not be null", binding);
		String ownerUserId = this.identityReservations.get(binding);
		return ownerUserId == null ? null : new ExternalIdentityReservation(binding, ownerUserId);
	}

	private User findUserByIdentityBinding(ExternalIdentityBinding binding) {
		for (User user : this.usersById.values()) {
			ExternalIdentity externalIdentity = user.getExternalIdentity();
			if (externalIdentity != null && externalIdentity.issuer().equals(binding.issuer())
					&& externalIdentity.subject().equals(binding.subject()))
				return user;
			if (user.getLocalIdentityBindings().contains(binding))
				return user;
		}
		return null;
	}

	@Override
	public synchronized User linkLocalIdentity(String userId, ExternalIdentityBinding binding) {
		assertExternalIdentityStoreOpen();
		DBC.PRE.assertNotEmpty("userId must not be empty", userId);
		DBC.PRE.assertNotNull("binding must not be null", binding);
		User existing = this.usersById.get(userId);
		if (existing == null)
			throw new IllegalArgumentException("The local account does not exist");
		if (existing.getUserState() == UserState.REMOTE || existing.getExternalIdentity() != null)
			throw new IllegalStateException("A REMOTE user cannot own a local identity binding");
		if (findUserByIdentityBinding(binding) != null)
			throw new IllegalStateException("The external identity is already bound to a user");

		String reservedOwner = this.identityReservations.get(binding);
		if (reservedOwner != null && !reservedOwner.equals(userId))
			throw new IllegalStateException("The external identity is reserved for another user");

		Set<ExternalIdentityBinding> bindings = new HashSet<>(existing.getLocalIdentityBindings());
		bindings.add(binding);
		User updated = existing.withLocalIdentityBindings(bindings)
				.withAuthorizationVersion(existing.getAuthorizationVersion() + 1);
		try {
			writeUserXml(updated);
		} catch (Exception e) {
			throw new PrivilegeException("Failed to persist local external identity binding", e);
		}
		this.usersByUsername.put(evaluateUsername(updated.getUsername()), updated);
		this.usersById.put(userId, updated);
		if (reservedOwner == null) {
			this.identityReservations.put(binding, userId);
			persistIdentityReservations();
		}
		return updated;
	}

	@Override
	public synchronized User unlinkLocalIdentity(String userId, ExternalIdentityBinding binding) {
		assertExternalIdentityStoreOpen();
		DBC.PRE.assertNotEmpty("userId must not be empty", userId);
		DBC.PRE.assertNotNull("binding must not be null", binding);
		User existing = this.usersById.get(userId);
		if (existing == null || !existing.getLocalIdentityBindings().contains(binding))
			throw new IllegalArgumentException("The local identity binding does not belong to this user");
		String reservedOwner = this.identityReservations.get(binding);
		if (reservedOwner != null && !reservedOwner.equals(userId))
			throw new IllegalStateException("The external identity reservation belongs to another user");
		if (reservedOwner == null) {
			this.identityReservations.put(binding, userId);
			persistIdentityReservations();
		}

		Set<ExternalIdentityBinding> bindings = new HashSet<>(existing.getLocalIdentityBindings());
		bindings.remove(binding);
		User updated = existing.withLocalIdentityBindings(bindings)
				.withAuthorizationVersion(existing.getAuthorizationVersion() + 1);
		try {
			writeUserXml(updated);
		} catch (Exception e) {
			throw new PrivilegeException("Failed to persist local external identity unlink", e);
		}
		this.usersByUsername.put(evaluateUsername(updated.getUsername()), updated);
		this.usersById.put(userId, updated);
		return updated;
	}

	@Override
	public synchronized void releaseIdentityReservation(ExternalIdentityBinding binding, String expectedOwnerUserId) {
		assertExternalIdentityStoreOpen();
		DBC.PRE.assertNotNull("binding must not be null", binding);
		DBC.PRE.assertNotEmpty("expectedOwnerUserId must not be empty", expectedOwnerUserId);
		String ownerUserId = this.identityReservations.get(binding);
		if (!expectedOwnerUserId.equals(ownerUserId))
			throw new IllegalStateException("The external identity reservation owner does not match");
		if (findUserByIdentityBinding(binding) != null)
			throw new IllegalStateException("An active external identity binding cannot be released");
		this.identityReservations.remove(binding);
		try {
			persistIdentityReservations();
		} catch (RuntimeException e) {
			this.identityReservations.put(binding, ownerUserId);
			throw e;
		}
	}

	@Override
	public synchronized User createOrResolveExternalIdentity(User candidate) {
		assertExternalIdentityStoreOpen();
		DBC.PRE.assertNotNull("candidate must not be null", candidate);
		ExternalIdentity identity = candidate.getExternalIdentity();
		DBC.PRE.assertNotNull("candidate must have an external identity", identity);
		ExternalIdentityPersistenceSupport.validateNewCandidate(candidate);

		ExternalIdentityBinding binding = new ExternalIdentityBinding(identity.issuer(), identity.subject());
		User existingIdentity = findUserByIdentityBinding(binding);
		if (existingIdentity != null) {
			if (existingIdentity.getExternalIdentity() == null)
				throw new IllegalStateException("The external identity is linked to a local user");
			if (existingIdentity.getUserState() != UserState.REMOTE
					|| existingIdentity.getExternalIdentity().blocked())
				throw new IllegalStateException("The external identity is disabled or blocked");
			return existingIdentity;
		}
		if (this.identityReservations.containsKey(binding))
			throw new IllegalStateException("The external identity is reserved and cannot be provisioned automatically");

		String username = evaluateUsername(candidate.getUsername());
		if (this.usersByUsername.containsKey(username))
			throw new IllegalStateException("The external identity username is already assigned");

		String userId = UUID.randomUUID().toString();
		assertUserFilenameAvailable(userId);
		User created = candidate.withUserId(userId);
		try {
			writeUserXml(created);
		} catch (Exception e) {
			throw new PrivilegeException("Failed to persist external identity", e);
		}
		this.identityReservations.put(binding, userId);
		persistIdentityReservations();
		this.usersByUsername.put(username, created);
		this.usersById.put(userId, created);
		return created;
	}

	@Override
	public synchronized User updateExternalIdentity(String userId, ExternalIdentity externalIdentity) {
		assertExternalIdentityStoreOpen();
		DBC.PRE.assertNotEmpty("userId must not be empty", userId);
		DBC.PRE.assertNotNull("externalIdentity must not be null", externalIdentity);

		User existing = this.usersById.get(userId);
		if (existing == null || existing.getExternalIdentity() == null
				|| !existing.getExternalIdentity().hasSameBinding(externalIdentity))
			throw new IllegalArgumentException("External identity binding does not match the stored user");
		if (existing.getUserState() != UserState.REMOTE)
			throw new IllegalStateException("External identity user is not in REMOTE state");

		ExternalIdentity controls = externalIdentity
				.withMappedGroups(existing.getExternalIdentity().mappedGroups())
				.withMappedRoles(existing.getExternalIdentity().mappedRoles());
		if (existing.getExternalIdentity().equals(controls)) {
			ExternalIdentityPersistenceSupport.withEffectiveAccess(existing, controls, this.groups,
					this.groups::get, this.roles, this.roles::containsKey, false);
			return existing;
		}
		User updated = ExternalIdentityPersistenceSupport.withEffectiveAccess(existing, controls, this.groups,
				this.groups::get, this.roles, this.roles::containsKey, true);
		persistExternalIdentityUser(existing, updated);
		return updated;
	}

	@Override
	public synchronized User applyExternalIdentityRoles(String userId, Set<String> mappedRoles) {
		assertExternalIdentityStoreOpen();
		DBC.PRE.assertNotEmpty("userId must not be empty", userId);
		DBC.PRE.assertNotNull("mappedRoles must not be null", mappedRoles);

		User existing = this.usersById.get(userId);
		if (existing == null || existing.getExternalIdentity() == null)
			throw new IllegalArgumentException("The user is not a linked external identity");
		return applyExternalIdentityAccess(userId, existing.getExternalIdentity().mappedGroups(), mappedRoles);
	}

	@Override
	public synchronized User applyExternalIdentityAccess(String userId, Set<String> mappedGroups,
			Set<String> mappedRoles) {
		assertExternalIdentityStoreOpen();
		DBC.PRE.assertNotEmpty("userId must not be empty", userId);
		DBC.PRE.assertNotNull("mappedGroups must not be null", mappedGroups);
		DBC.PRE.assertNotNull("mappedRoles must not be null", mappedRoles);

		User existing = this.usersById.get(userId);
		if (existing == null || existing.getExternalIdentity() == null)
			throw new IllegalArgumentException("The user is not a linked external identity");
		if (existing.getUserState() != UserState.REMOTE)
			throw new IllegalStateException("External identity user is not in REMOTE state");

		ExternalIdentity identity = existing.getExternalIdentity().withMappedGroups(mappedGroups).withMappedRoles(mappedRoles);
		User updated = ExternalIdentityPersistenceSupport.withEffectiveAccess(existing, identity, this.groups,
				this.groups::get, this.roles, this.roles::containsKey, false);
		if (existing.getGroups().equals(updated.getGroups()) && existing.getRoles().equals(updated.getRoles())
				&& existing.getExternalIdentity().equals(identity))
			return existing;
		persistExternalIdentityUser(existing, updated);
		return updated;
	}

	private void persistExternalIdentityUser(User existing, User updated) {
		try {
			writeUserXml(updated);
		} catch (Exception e) {
			throw new PrivilegeException("Failed to update external identity " + existing.getUserId(), e);
		}
		this.usersByUsername.put(evaluateUsername(updated.getUsername()), updated);
		this.usersById.put(updated.getUserId(), updated);
	}


	private void assertExternalIdentityStoreOpen() {
		assertStoreOpen();
		if (!this.externalIdentitiesEnabled || this.externalIdentityLock == null
				|| !this.externalIdentityLock.isValid())
			throw new UnsupportedOperationException("External identities require the exclusive per-element store mode");
	}

	private void assertStoreOpen() {
		if (this.closed)
			throw new IllegalStateException("Per-element persistence handler is closed");
		if (this.storageFailed)
			throw new IllegalStateException("Per-element persistence is unavailable after a storage failure");
		if (this.monolithicStoreLocks.isEmpty()
				|| this.monolithicStoreLocks.stream().anyMatch(lock -> !lock.lock().isValid()))
			throw new IllegalStateException("The monolithic privilege store locks are not held");
		if (this.storeLock == null || !this.storeLock.isValid())
			throw new IllegalStateException("The exclusive per-element store lock is not held");
	}

	@Override
	public synchronized boolean hasUser(String username) {
		return this.usersByUsername.containsKey(evaluateUsername(username));
	}

	@Override
	public synchronized Group getGroup(String groupName) {
		return this.groups.get(groupName);
	}

	@Override
	public synchronized Role getRole(String roleName) {
		return this.roles.get(roleName);
	}

	@Override
	public synchronized PersonalAccessToken getAccessToken(String tokenId) {
		return this.tokens.get(tokenId);
	}

	@Override
	public synchronized List<PersonalAccessToken> getAccessTokensForUser(String username) {
		return this.tokens.values().stream().filter(t -> t.username().equals(username)).toList();
	}

	private String evaluateUsername(String username) {
		return this.caseInsensitiveUsername ? username.toLowerCase(Locale.ROOT) : username;
	}

	private void assertUserFilenameAvailable(String userId) {
		File userFile = new File(this.modelUsersDir, FileHelper.toSafeFilename(userId) + ".xml");
		if (Files.exists(userFile.toPath(), LinkOption.NOFOLLOW_LINKS))
			throw new IllegalStateException("A user file with the same sanitized ID already exists: " + userId);
	}

	private ReentrantLock getLock(String prefix, String id) {
		return this.locks.computeIfAbsent(prefix + ":" + id, k -> new ReentrantLock());
	}

	@Override
	public synchronized void addUser(User user) {
		assertStoreOpen();
		DBC.PRE.assertNotNull("user may not be null", user);
		if (user.getExternalIdentity() != null)
			throw new UnsupportedOperationException("External identities must use createOrResolveExternalIdentity");
		if (!user.getLocalIdentityBindings().isEmpty())
			throw new UnsupportedOperationException("Local external identity bindings must use linkLocalIdentity");
		DBC.PRE.assertNotEmpty("userId must not be empty for user " + user.username(), user.userId());

		String username = evaluateUsername(user.getUsername());
		ReentrantLock lock = getLock("user", user.getUserId());
		lock.lock();
		try {
			if (this.usersByUsername.containsKey(username))
				throw new IllegalStateException(
						format("The user with username {0} already exists!", user.getUsername()));
			if (this.usersById.containsKey(user.getUserId()))
				throw new IllegalStateException(format("The user with user ID {0} already exists!", user.getUserId()));
			assertUserFilenameAvailable(user.getUserId());

			writeUserXml(user);
			if (!user.isHistoryEmpty())
				writeUserState(user.getUserId(), user.getHistory());

			this.usersByUsername.put(username, user);
			this.usersById.put(user.getUserId(), user);
		} catch (Exception e) {
			if (e instanceof RuntimeException re)
				throw re;
			throw new PrivilegeException("Failed to add user " + user.getUsername(), e);
		} finally {
			lock.unlock();
		}
	}

	@Override
	public synchronized void replaceUser(User user) {
		assertStoreOpen();
		DBC.PRE.assertNotNull("user may not be null", user);
		DBC.PRE.assertNotEmpty("userId must not be empty for user " + user.username(), user.userId());

		String username = evaluateUsername(user.getUsername());
		ReentrantLock lock = getLock("user", user.getUserId());
		lock.lock();
		try {
			User currentByUsername = this.usersByUsername.get(username);
			if (currentByUsername == null)
				throw new IllegalStateException(
						format("The user with username {0} does not exist!", user.getUsername()));
			User currentById = this.usersById.get(user.getUserId());
			if (currentById == null)
				throw new IllegalStateException(format("The user with user ID {0} does not exist!", user.getUserId()));
			if (!currentByUsername.getUserId().equals(user.getUserId()) || !currentById
					.getUsername()
					.equals(user.getUsername()))
				throw new IllegalStateException(
						format("User ID or username cannot be changed for user {0}!", user.getUsername()));
			validateExternalIdentityUserUpdate(currentById, user);
			if (currentById.getUserState() == UserState.REMOTE && hasAuthorizationChanges(currentById, user))
				user = user.withAuthorizationVersion(currentById.getAuthorizationVersion() + 1);

			if (hasStaticUserChanges(currentById, user))
				writeUserXml(user);

			if (!Objects.equals(currentById.getHistory(), user.getHistory()))
				writeUserState(user.getUserId(), user.getHistory());

			this.usersByUsername.put(username, user);
			this.usersById.put(user.getUserId(), user);
		} catch (Exception e) {
			if (e instanceof RuntimeException re)
				throw re;
			throw new PrivilegeException("Failed to replace user " + user.getUsername(), e);
		} finally {
			lock.unlock();
		}
	}

	@Override
	public synchronized boolean updateUserState(User user) {
		assertStoreOpen();
		DBC.PRE.assertNotNull("user may not be null", user);
		DBC.PRE.assertNotEmpty("userId must not be empty for user " + user.username(), user.userId());

		String username = evaluateUsername(user.getUsername());
		ReentrantLock lock = getLock("user", user.getUserId());
		lock.lock();
		try {
			User currentById = this.usersById.get(user.getUserId());
			if (currentById == null)
				return false;
			if (currentById.getExternalIdentity() != null
					&& currentById.getAuthorizationVersion() != user.getAuthorizationVersion())
				return false;
			validateExternalIdentityUserUpdate(currentById, user);
			if (currentById.getUserState() == UserState.REMOTE && hasAuthorizationChanges(currentById, user)) {
				user = user.withAuthorizationVersion(currentById.getAuthorizationVersion() + 1);
				writeUserXml(user);
			}

			writeUserState(user.getUserId(), user.getHistory());
			this.usersByUsername.put(username, user);
			this.usersById.put(user.getUserId(), user);
			return true;
		} catch (Exception e) {

			if (e instanceof RuntimeException re)
				throw re;
			throw new PrivilegeException("Failed to update user state for " + user.getUsername(), e);
		} finally {
			lock.unlock();
		}
	}

	private void validateExternalIdentityUserUpdate(User currentUser, User updatedUser) {
		if (!Objects.equals(currentUser.getExternalIdentity(), updatedUser.getExternalIdentity()))
			throw new UnsupportedOperationException("External identity controls must use the dedicated update operation");
		if (!Objects.equals(currentUser.getLocalIdentityBindings(), updatedUser.getLocalIdentityBindings()))
			throw new UnsupportedOperationException("Local external identity bindings must use linkLocalIdentity or unlinkLocalIdentity");
		if (updatedUser.getExternalIdentity() != null && !this.externalIdentitiesEnabled)
			throw new IllegalArgumentException("External identities are not enabled for this store");
		ExternalIdentityPersistenceSupport.validateEffectiveAccess(updatedUser);
	}

	private boolean hasStaticUserChanges(User u1, User u2) {
		return !Objects.equals(u1.getUserId(), u2.getUserId())
				|| !Objects.equals(u1.getUsername(), u2.getUsername())
				|| !Objects.equals(u1.getFirstname(), u2.getFirstname())
				|| !Objects.equals(u1.getLastname(), u2.getLastname())
				|| !Objects.equals(u1.getUserState(), u2.getUserState())
				|| !Objects.equals(u1.getLocale(), u2.getLocale())
				|| !Objects.equals(u1.getPasswordCrypt(), u2.getPasswordCrypt())
				|| !Objects.equals(u1.getRoles(), u2.getRoles())
				|| !Objects.equals(u1.getGroups(), u2.getGroups())
				|| !Objects.equals(u1.getProperties(), u2.getProperties())
				|| !Objects.equals(u1.getExternalIdentity(), u2.getExternalIdentity())
				|| !Objects.equals(u1.getLocalIdentityBindings(), u2.getLocalIdentityBindings())
				|| u1.getAuthorizationVersion() != u2.getAuthorizationVersion()
				|| u1.isPasswordChangeRequested() != u2.isPasswordChangeRequested();
	}

	private boolean hasAuthorizationChanges(User u1, User u2) {
		return !Objects.equals(u1.getUserState(), u2.getUserState())
				|| !Objects.equals(u1.getRoles(), u2.getRoles())
				|| !Objects.equals(u1.getGroups(), u2.getGroups());
	}

	@Override
	public synchronized User removeUserById(String userId) {
		assertStoreOpen();
		DBC.PRE.assertNotEmpty("userId must not be empty", userId);
		ReentrantLock lock = getLock("user", userId);
		lock.lock();
		try {
			User user = this.usersById.remove(userId);
			if (user != null) {
				this.usersByUsername.remove(evaluateUsername(user.getUsername()));
				deleteUserFiles(userId);
			}
			return user;
		} finally {
			lock.unlock();
		}
	}

	@Override
	public synchronized void addRole(Role role) {
		assertStoreOpen();
		DBC.PRE.assertNotNull("role may not be null", role);
		ReentrantLock lock = getLock("role", role.getName());
		lock.lock();
		try {
			if (this.roles.containsKey(role.getName()))
				throw new IllegalStateException(format("The role {0} already exists!", role.getName()));
			writeRoleXml(role);
			this.roles.put(role.getName(), role);
		} catch (Exception e) {
			if (e instanceof RuntimeException re)
				throw re;
			throw new PrivilegeException("Failed to add role " + role.getName(), e);
		} finally {
			lock.unlock();
		}
	}

	@Override
	public synchronized void replaceRole(Role role) {
		assertStoreOpen();
		DBC.PRE.assertNotNull("role may not be null", role);
		ReentrantLock lock = getLock("role", role.getName());
		lock.lock();
		try {
			if (!this.roles.containsKey(role.getName()))
				throw new IllegalStateException(format("The role {0} does not exist!", role.getName()));
			writeRoleXml(role);
			this.roles.put(role.getName(), role);
		} catch (Exception e) {
			if (e instanceof RuntimeException re)
				throw re;
			throw new PrivilegeException("Failed to replace role " + role.getName(), e);
		} finally {
			lock.unlock();
		}
	}

	@Override
	public synchronized Role removeRole(String roleName) {
		DBC.PRE.assertNotEmpty("roleName must not be empty", roleName);
		ReentrantLock lock = getLock("role", roleName);
		lock.lock();
		try {
			Role role = this.roles.remove(roleName);
			if (role != null)
				deleteRoleFile(roleName);
			return role;
		} finally {
			lock.unlock();
		}
	}

	@Override
	public synchronized void addGroup(Group group) {
		DBC.PRE.assertNotNull("group may not be null", group);
		ReentrantLock lock = getLock(GROUP, group.name());
		lock.lock();
		try {
			if (this.groups.containsKey(group.name()))
				throw new IllegalStateException(format("The group {0} already exists!", group.name()));
			writeGroupXml(group);
			this.groups.put(group.name(), group);
		} catch (Exception e) {
			if (e instanceof RuntimeException re)
				throw re;
			throw new PrivilegeException("Failed to add group " + group.name(), e);
		} finally {
			lock.unlock();
		}
	}

	@Override
	public synchronized void replaceGroup(Group group) {
		DBC.PRE.assertNotNull("group may not be null", group);
		ReentrantLock lock = getLock(GROUP, group.name());
		lock.lock();
		try {
			if (!this.groups.containsKey(group.name()))
				throw new IllegalStateException(format("The group {0} does not exist!", group.name()));
			writeGroupXml(group);
			this.groups.put(group.name(), group);
		} catch (Exception e) {
			if (e instanceof RuntimeException re)
				throw re;
			throw new PrivilegeException("Failed to replace group " + group.name(), e);
		} finally {
			lock.unlock();
		}
	}

	@Override
	public synchronized Group removeGroup(String groupName) {
		DBC.PRE.assertNotEmpty("groupName must not be empty", groupName);
		ReentrantLock lock = getLock(GROUP, groupName);
		lock.lock();
		try {
			Group group = this.groups.remove(groupName);
			if (group != null)
				deleteGroupFile(groupName);
			return group;
		} finally {
			lock.unlock();
		}
	}

	@Override
	public synchronized void addAccessToken(PersonalAccessToken accessToken) {
		DBC.PRE.assertNotNull("accessToken may not be null", accessToken);
		ReentrantLock lock = getLock(TOKEN, accessToken.tokenId());
		lock.lock();
		try {
			if (this.tokens.containsKey(accessToken.tokenId()))
				throw new IllegalStateException(
						format("The personal access token {0} already exists!", accessToken.tokenId()));
			writeTokenXml(accessToken);
			if (accessToken.lastUsed() != null)
				writeTokenState(accessToken.tokenId(), accessToken.lastUsed());
			this.tokens.put(accessToken.tokenId(), accessToken);
		} catch (Exception e) {
			if (e instanceof RuntimeException re)
				throw re;
			throw new PrivilegeException("Failed to add personal access token " + accessToken.tokenId(), e);
		} finally {
			lock.unlock();
		}
	}

	@Override
	public synchronized PersonalAccessToken removeAccessToken(String tokenId) {
		DBC.PRE.assertNotEmpty("tokenId must not be empty", tokenId);
		ReentrantLock lock = getLock(TOKEN, tokenId);
		lock.lock();
		try {
			PersonalAccessToken token = this.tokens.remove(tokenId);
			if (token != null)
				deleteTokenFiles(tokenId);
			return token;
		} finally {
			lock.unlock();
		}
	}

	@Override
	public synchronized boolean updateAccessTokenLastUsed(String tokenId, ZonedDateTime lastUsed) {
		DBC.PRE.assertNotEmpty("tokenId must not be empty", tokenId);
		DBC.PRE.assertNotNull("lastUsed may not be null", lastUsed);
		ReentrantLock lock = getLock(TOKEN, tokenId);
		lock.lock();
		try {
			PersonalAccessToken token = this.tokens.get(tokenId);
			if (token == null)
				return false;
			writeTokenState(tokenId, lastUsed);
			this.tokens.put(tokenId, token.withLastUsed(lastUsed));
			return true;
		} catch (Exception e) {
			if (e instanceof RuntimeException re)
				throw re;
			throw new PrivilegeException("Failed to update token last used for " + tokenId, e);
		} finally {
			lock.unlock();
		}
	}

	@Override
	public synchronized List<CertificateStub> getAllSessions() {
		assertStoreOpen();
		if (!this.persistSessions)
			return List.of();
		if (this.stateSessionsDir == null || !this.stateSessionsDir.exists())
			return List.of();
		File[] files = this.stateSessionsDir.listFiles((d, name) -> name.endsWith(PROPERTIES_SUFFIX));
		if (files == null || files.length == 0)
			return List.of();

		List<CertificateStub> sessions = new ArrayList<>();
		for (File file : files) {
			CertificateStub stub = readSessionState(file);
			if (stub != null)
				sessions.add(stub);
		}
		return sessions;
	}

	@Override
	public void addSession(Certificate certificate) {
		if (!this.persistSessions)
			return;
		DBC.PRE.assertNotNull("certificate may not be null", certificate);
		ReentrantLock lock = getLock(SESSION, certificate.getSessionId());
		lock.lock();
		try {
			writeSessionState(certificate);
		} finally {
			lock.unlock();
		}
	}

	@Override
	public void updateSession(Certificate certificate) {
		if (!this.persistSessions)
			return;
		DBC.PRE.assertNotNull("certificate may not be null", certificate);
		ReentrantLock lock = getLock(SESSION, certificate.getSessionId());
		lock.lock();
		try {
			writeSessionState(certificate);
		} finally {
			lock.unlock();
		}
	}

	@Override
	public void removeSession(String sessionId) {
		if (!this.persistSessions)
			return;
		DBC.PRE.assertNotEmpty("sessionId must not be empty", sessionId);
		ReentrantLock lock = getLock(SESSION, sessionId);
		lock.lock();
		try {
			deleteSessionFile(sessionId);
		} finally {
			lock.unlock();
		}
	}

	@Override
	public boolean persist() throws XMLStreamException, IOException {
		return false;
	}

	@Override
	public synchronized void initialize(Map<String, String> paramsMap) {
		if (this.parameterMap != null || this.closed)
			throw new IllegalStateException("Per-element persistence handler may only be initialized once");
		this.parameterMap = Map.copyOf(paramsMap);
		this.verbose = parseBoolean(paramsMap.getOrDefault(PARAM_VERBOSE, "false"));
		this.caseInsensitiveUsername = parseBoolean(
				this.parameterMap.getOrDefault(PARAM_CASE_INSENSITIVE_USERNAME, "true"));
		this.autoMigrateMonolithic = parseBoolean(
				this.parameterMap.getOrDefault(PARAM_AUTO_MIGRATE_MONOLITHIC, "true"));
		this.externalIdentitiesEnabled = parseBoolean(
				this.parameterMap.getOrDefault(PARAM_EXTERNAL_IDENTITIES_ENABLED, "false"));
		this.persistSessions = parseBoolean(
				this.parameterMap.getOrDefault(PARAM_PERSIST_SESSIONS, PARAM_PERSIST_SESSIONS_DEF));

		String basePathStr = this.parameterMap.get(PARAM_BASE_PATH);
		if (isEmpty(basePathStr)) {
			String msg = "[{0}] Defined parameter {1} is missing!";
			msg = format(msg, PersistenceHandler.class.getName(), PARAM_BASE_PATH);
			throw new PrivilegeException(msg);
		}

		this.basePath = new File(basePathStr);
		if (!this.basePath.exists() && !this.basePath.mkdirs()) {
			String msg = "[{0}] Could not create base path directory at {1}";
			msg = format(msg, PersistenceHandler.class.getName(), this.basePath.getAbsolutePath());
			throw new PrivilegeException(msg);
		}

		String modelDirName = this.parameterMap.getOrDefault(PARAM_MODEL_DIR, PARAM_MODEL_DIR_DEF);
		String stateDirName = this.parameterMap.getOrDefault(PARAM_STATE_DIR, PARAM_STATE_DIR_DEF);

		File modelDir = new File(this.basePath, modelDirName);
		File stateDir = new File(this.basePath, stateDirName);

		this.modelUsersDir = new File(modelDir, "users");
		this.modelRolesDir = new File(modelDir, "roles");
		this.modelGroupsDir = new File(modelDir, "groups");
		this.modelTokensDir = new File(modelDir, "tokens");
		this.identityReservationsFile = new File(modelDir, "identity-reservations.xml");

		this.stateUsersDir = new File(stateDir, "users");
		this.stateTokensDir = new File(stateDir, "tokens");
		this.stateSessionsDir = new File(stateDir, "sessions");
		this.migrationStateFile = new File(this.basePath, ".per-element-migration.properties");
		this.externalIdentityLockFile = resolveExternalIdentityLockFile();

		try {
			boolean existingStore = hasExistingPerElementStore();
			acquireMonolithicStoreLocks();
			acquireExternalIdentityStoreLocks();
			ensureDirectories(existingStore);
			reload();
		} catch (RuntimeException e) {
			close();
			throw e;
		}
	}

	private File resolveExternalIdentityLockFile() {
		String usersFileName = this.parameterMap.getOrDefault(PARAM_USERS_FILE, PARAM_USERS_FILE_DEF);
		File usersFile = new File(usersFileName);
		if (!usersFile.isAbsolute())
			usersFile = new File(this.basePath, usersFileName);
		return new File(usersFile.getAbsolutePath() + ".external-identities.lock");
	}

	private void acquireMonolithicStoreLocks() {
		Set<Path> lockPaths = new TreeSet<>(Comparator.comparing(Path::toString));
		try {
			for (File dataFile : monolithicFiles().values())
				lockPaths.add(Path.of(dataFile.getCanonicalPath() + ".strolch-store.lock"));
		} catch (IOException e) {
			throw new PrivilegeException("Could not acquire monolithic privilege store locks", e);
		}
		XmlPersistenceSupport.acquireLocks(lockPaths, lockPath -> {
			Files.createDirectories(lockPath.getParent());
			return openLockChannel(lockPath);
		}, this.monolithicStoreLocks::add,
				"Another process already owns a monolithic privilege store file",
				"Another handler already owns a monolithic privilege store file",
				"Could not acquire monolithic privilege store locks");
	}

	private void acquireExternalIdentityStoreLocks() {
		Path lockPath = this.basePath.toPath().resolve(".per-element.strolch-store.lock");
		XmlPersistenceSupport.acquireLocks(List.of(lockPath), this::openLockChannel, lock -> {
			this.storeLockChannel = lock.channel();
			this.storeLock = lock.lock();
		}, "Another process already owns the per-element XML store",
				"Another handler already owns the per-element XML store",
				"Could not acquire the per-element XML store lock");

		if (!this.externalIdentitiesEnabled) {
			if (this.externalIdentityLockFile.exists() || this.identityReservationsFile.exists())
				throw new PrivilegeException("This per-element store is reserved for external identities; enable "
						+ PARAM_EXTERNAL_IDENTITIES_ENABLED + " to use it");
			return;
		}

		XmlPersistenceSupport.acquireLocks(List.of(this.externalIdentityLockFile.toPath()), this::openLockChannel,
				lock -> {
					this.externalIdentityLockChannel = lock.channel();
					this.externalIdentityLock = lock.lock();
				}, "Another process already owns the external identity per-element store",
					"Another handler already owns the per-element XML store",
					"Could not acquire the per-element XML store lock");
	}

	private FileChannel openLockChannel(Path lockPath) throws IOException {
		try {
			Files.createFile(lockPath,
					PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rw-------")));
		} catch (FileAlreadyExistsException ignored) {
			// The lock file is persistent; only the operating-system lock is transient.
		}
		return FileChannel.open(lockPath, StandardOpenOption.WRITE, LinkOption.NOFOLLOW_LINKS);
	}

	@Override
	public synchronized void close() {
		if (this.closed)
			return;
		this.closed = true;
		releaseLock(this.externalIdentityLock, this.externalIdentityLockChannel, "external identity per-element store");
		this.externalIdentityLock = null;
		this.externalIdentityLockChannel = null;
		releaseLock(this.storeLock, this.storeLockChannel, "per-element store");
		this.storeLock = null;
		this.storeLockChannel = null;
		for (int i = this.monolithicStoreLocks.size() - 1; i >= 0; i--) {
			XmlPersistenceSupport.StoreLock lock = this.monolithicStoreLocks.get(i);
			releaseLock(lock.lock(), lock.channel(), "monolithic privilege store");
		}
		this.monolithicStoreLocks.clear();
	}

	private void releaseLock(FileLock lock, FileChannel channel, String description) {
		try {
			if (lock != null)
				lock.release();
		} catch (IOException e) {
			logger.warn("Failed to release {} lock", description, e);
		} finally {
			try {
				if (channel != null)
					channel.close();
			} catch (IOException e) {
				logger.warn("Failed to close {} lock channel", description, e);
			}
		}
	}

	private boolean hasExistingPerElementStore() {
		if (this.migrationStateFile.exists()
				|| new File(this.basePath, ".per-element.strolch-store.lock").exists())
			return true;
		return List.of(this.modelUsersDir, this.modelRolesDir, this.modelGroupsDir, this.modelTokensDir,
				this.stateUsersDir, this.stateTokensDir, this.stateSessionsDir).stream().anyMatch(File::exists);
	}

	private void ensureDirectories(boolean existingStore) {
		if (existingStore)
			verifyModelDirectories();
		else {
			ensureDir(this.modelUsersDir);
			ensureDir(this.modelRolesDir);
			ensureDir(this.modelGroupsDir);
			ensureDir(this.modelTokensDir);
		}
		ensureDir(this.stateUsersDir);
		ensureDir(this.stateTokensDir);
		ensureDir(this.stateSessionsDir);
	}

	private void ensureDir(File dir) {
		if (dir.exists() && !dir.isDirectory())
			throw new PrivilegeException("Expected a directory at " + dir.getAbsolutePath());
		if (!dir.exists() && !dir.mkdirs())
			throw new PrivilegeException("Could not create directory at " + dir.getAbsolutePath());
	}

	private void verifyModelDirectories() {
		for (File dir : List.of(this.modelUsersDir, this.modelRolesDir, this.modelGroupsDir, this.modelTokensDir)) {
			if (!dir.isDirectory())
				throw new PrivilegeException("Required model directory is missing or unavailable: "
						+ dir.getAbsolutePath());
		}
	}

	@Override
	public synchronized boolean reload() {
		assertStoreOpen();
		long start = System.currentTimeMillis();
		verifyModelDirectories();

		if (this.autoMigrateMonolithic)
			migrateMonolithicFiles();
		else if (this.migrationStateFile.exists()) {
			try {
				Properties state = readProperties(this.migrationStateFile);
				verifyMigrationBackup(state);
				if (!"complete".equals(state.getProperty("status")))
					throw new PrivilegeException("Incomplete migration requires automatic migration or manual recovery");
			} catch (IOException e) {
				throw new PrivilegeException("Could not verify per-element migration state", e);
			}
		}

		long tmp = System.currentTimeMillis();
		// ROLES
		Map<String, Role> loadedRoles = new HashMap<>();
		for (File file : listXmlFiles(this.modelRolesDir)) {
			PrivilegeRolesSaxReader reader = new PrivilegeRolesSaxReader(this.verbose);
			XmlHelper.parseDocument(file, reader, this.verbose);
			for (Role role : reader.getRoles().values()) {
				if (loadedRoles.containsKey(role.getName()))
					throw new IllegalStateException(format("The role {0} already exists!", role.getName()));
				loadedRoles.put(role.getName(), role);
			}
		}

		// GROUPS
		Map<String, Group> loadedGroups = new HashMap<>();
		for (File file : listXmlFiles(this.modelGroupsDir)) {
			PrivilegeGroupsSaxReader reader = new PrivilegeGroupsSaxReader(this.verbose);
			XmlHelper.parseDocument(file, reader, this.verbose);
			for (Group group : reader.getGroups().values()) {
				if (loadedGroups.containsKey(group.name()))
					throw new IllegalStateException(format("The group {0} already exists!", group.name()));
				loadedGroups.put(group.name(), group);
			}
		}

		// TOKENS
		Map<String, PersonalAccessToken> loadedTokens = new HashMap<>();
		for (File file : listXmlFiles(this.modelTokensDir)) {
			PrivilegeTokensSaxReader reader = new PrivilegeTokensSaxReader(this.verbose);
			XmlHelper.parseDocument(file, reader, this.verbose);
			for (PersonalAccessToken token : reader.getTokens().values()) {
				if (loadedTokens.containsKey(token.tokenId()))
					throw new IllegalStateException(
							format("The personal access token {0} already exists!", token.tokenId()));
				loadedTokens.put(token.tokenId(), token);
			}
		}

		// USERS
		Map<String, User> loadedUsersByUsername = new HashMap<>();
		Map<String, User> loadedUsersById = new HashMap<>();
		Map<ExternalIdentityBinding, String> loadedReservations = new HashMap<>();
		Set<ExternalIdentityBinding> explicitReservations = new HashSet<>();
		if (this.identityReservationsFile.isFile()) {
			PrivilegeUsersSaxReader reader = new PrivilegeUsersSaxReader(this.caseInsensitiveUsername, this.verbose);
			XmlHelper.parseDocument(this.identityReservationsFile, reader, this.verbose);
			for (ExternalIdentityReservation reservation : reader.getIdentityReservations()) {
				if (loadedReservations.putIfAbsent(reservation.binding(), reservation.ownerUserId()) != null)
					throw new PrivilegeException("Duplicate external identity reservation in per-element store");
				explicitReservations.add(reservation.binding());
			}
		}
		Set<ExternalIdentityBinding> loadedIdentityBindings = new HashSet<>();
		for (File file : listXmlFiles(this.modelUsersDir)) {
			PrivilegeUsersSaxReader reader = new PrivilegeUsersSaxReader(this.caseInsensitiveUsername, this.verbose);
			XmlHelper.parseDocument(file, reader, this.verbose);
			for (User user : reader.getUsersByUsername().values()) {
				ExternalIdentity externalIdentity = user.getExternalIdentity();
				Set<ExternalIdentityBinding> userBindings = new HashSet<>(user.getLocalIdentityBindings());
				if (externalIdentity != null) {
					User expectedAccess = ExternalIdentityPersistenceSupport.withEffectiveAccess(user, externalIdentity,
							loadedGroups, loadedGroups::get, loadedRoles, loadedRoles::containsKey, false);
					if (user.getUserState() != UserState.REMOTE || user.getPasswordCrypt() != null
							|| !expectedAccess.getGroups().equals(user.getGroups())
							|| !expectedAccess.getRoles().equals(user.getRoles()))
						throw new PrivilegeException("External identity user has inconsistent local access data: "
								+ user.getUserId());
					if (!userBindings.add(new ExternalIdentityBinding(externalIdentity.issuer(), externalIdentity.subject())))
						throw new PrivilegeException("User contains duplicate external identity bindings");
				}
				if (!userBindings.isEmpty() && !this.externalIdentitiesEnabled)
					throw new PrivilegeException(
							"The store contains external identity bindings but external identity mode is off");
				if (!user.getLocalIdentityBindings().isEmpty() && user.getUserState() == UserState.REMOTE)
					throw new PrivilegeException("A REMOTE user cannot own local external identity bindings");
				for (ExternalIdentityBinding binding : userBindings) {
					if (!loadedIdentityBindings.add(binding))
						throw new PrivilegeException("Duplicate external issuer/subject binding in per-element store");
					String ownerUserId = loadedReservations.putIfAbsent(binding, user.getUserId());
					if (ownerUserId != null && !ownerUserId.equals(user.getUserId()))
						throw new PrivilegeException("External identity reservation owner conflicts with active binding");
				}
				String username = evaluateUsername(user.getUsername());
				if (loadedUsersByUsername.containsKey(username))
					throw new IllegalStateException(
							format("The user with username {0} already exists!", user.getUsername()));
				if (loadedUsersById.containsKey(user.getUserId()))
					throw new IllegalStateException(
							format("The user with user ID {0} already exists!", user.getUserId()));
				loadedUsersByUsername.put(username, user);
				loadedUsersById.put(user.getUserId(), user);
			}
		}
		if (!this.externalIdentitiesEnabled && !loadedReservations.isEmpty())
			throw new PrivilegeException(
					"The store contains external identity reservations but external identity mode is off");
		boolean reservationsChanged = loadedReservations.size() != explicitReservations.size();

		// STATE HYDRATION - USERS
		for (Map.Entry<String, User> entry : loadedUsersById.entrySet()) {
			User user = entry.getValue();
			UserHistory stateHistory = readUserState(user.getUserId());
			if (stateHistory != null && !stateHistory.isEmpty()) {
				User hydratedUser = user.withHistory(stateHistory);
				loadedUsersById.put(hydratedUser.getUserId(), hydratedUser);
				loadedUsersByUsername.put(evaluateUsername(hydratedUser.getUsername()), hydratedUser);
			}
		}

		// STATE HYDRATION - TOKENS
		for (Map.Entry<String, PersonalAccessToken> entry : loadedTokens.entrySet()) {
			PersonalAccessToken token = entry.getValue();
			ZonedDateTime lastUsed = readTokenState(token.tokenId());
			if (lastUsed != null) {
				PersonalAccessToken hydratedToken = token.withLastUsed(lastUsed);
				loadedTokens.put(hydratedToken.tokenId(), hydratedToken);
			}
		}

		long end = System.currentTimeMillis();
		logger.info("Read files in {}", formatMillisecondsDuration(end - tmp));

		this.roles.clear();
		this.roles.putAll(loadedRoles);

		this.groups.clear();
		this.groups.putAll(loadedGroups);

		this.tokens.clear();
		this.tokens.putAll(loadedTokens);

		this.usersByUsername.clear();
		this.usersByUsername.putAll(loadedUsersByUsername);

		this.usersById.clear();
		this.usersById.putAll(loadedUsersById);
		this.identityReservations.clear();
		this.identityReservations.putAll(loadedReservations);
		if (reservationsChanged && !loadedReservations.isEmpty())
			persistIdentityReservations();

		logger.info("Read {} Users, {} Groups, {} Roles, {} Tokens", this.usersByUsername.size(), this.groups.size(),
				this.roles.size(), this.tokens.size());

		// validate referenced elements exist
		for (User user : this.usersByUsername.values()) {
			for (String roleName : user.getRoles()) {
				if (getRole(roleName) == null)
					logger.error("Role {} does not exist referenced by user {}", roleName, user.getUsername());
			}

			for (String groupName : user.getGroups()) {
				if (getGroup(groupName) == null)
					logger.error("Group {} does not exist referenced by user {}", groupName, user.getUsername());
			}
		}

		// validate referenced roles exist on groups
		for (Group group : this.groups.values()) {
			for (String roleName : group.roles()) {
				if (getRole(roleName) == null)
					logger.error("Role {} does not exist referenced by group {}", roleName, group.name());
			}
		}

		// validate users exist for tokens
		for (Iterator<PersonalAccessToken> iterator = this.tokens.values().iterator(); iterator.hasNext(); ) {
			PersonalAccessToken token = iterator.next();
			if (getUser(token.username()) == null) {
				logger.error("User {} does not exist referenced by token {}", token.username(), token.tokenId());
				iterator.remove();
			}
		}

		end = System.currentTimeMillis();
		if (this.autoMigrateMonolithic)
			completeMonolithicMigration();
		logger.info("Reloaded privilege model in {}", formatMillisecondsDuration(end - start));
		return true;
	}

	private boolean isModelEmpty() {
		return !hasFiles(this.modelUsersDir)
				&& !hasFiles(this.modelRolesDir)
				&& !hasFiles(this.modelGroupsDir)
				&& !hasFiles(this.modelTokensDir)
				&& !hasFiles(this.stateUsersDir)
				&& !hasFiles(this.stateTokensDir)
				&& !hasFiles(this.stateSessionsDir);
	}

	private boolean hasFiles(File dir) {
		if (!dir.exists() || !dir.isDirectory())
			return false;
		File[] files = dir.listFiles();
		if (files == null)
			return true;
		for (File file : files) {
			if (file.isFile() || Files.isSymbolicLink(file.toPath()) || file.isDirectory() && hasFiles(file))
				return true;
		}
		return false;
	}

	private List<File> listXmlFiles(File dir) {
		if (!dir.isDirectory())
			throw new PrivilegeException("Required model directory is missing or unavailable: "
					+ dir.getAbsolutePath());
		File[] files = dir.listFiles((d, name) -> name.endsWith(".xml"));
		if (files == null)
			throw new PrivilegeException("Could not list model directory " + dir.getAbsolutePath());
		if (files.length == 0)
			return List.of();
		List<File> list = new ArrayList<>(Arrays.asList(files));
		list.sort(Comparator.comparing(File::getName));
		return list;
	}

	private void migrateMonolithicFiles() {
		long start = System.currentTimeMillis();
		try {
			Properties state;
			if (this.migrationStateFile.exists()) {
				state = readProperties(this.migrationStateFile);
				verifyMigrationBackup(state);
				if ("complete".equals(state.getProperty("status"))) {
					deleteMigratedMonolithicSources(state);
					return;
				}
				if (!"in-progress".equals(state.getProperty("status"))
						&& !"converted".equals(state.getProperty("status")))
					throw new PrivilegeException("Invalid per-element migration state; refusing to continue");
			} else {
				Map<String, File> sources = monolithicFiles();
				List<String> sourceKeys = sources.entrySet()
						.stream()
						.filter(entry -> entry.getValue().exists())
						.map(Map.Entry::getKey)
						.toList();
				if (sourceKeys.isEmpty())
					return;
				if (!isModelEmpty())
					throw new PrivilegeException(
							"Monolithic privilege files exist beside a non-empty per-element model; manual recovery is required");

				File backupDirectory = createMonolithicBackup(sources, sourceKeys);
				state = new Properties();
				state.setProperty("status", "in-progress");
				state.setProperty("backup", backupDirectory.getCanonicalPath());
				state.setProperty("sources", String.join(",", sourceKeys));
				writePropertiesDurably(this.migrationStateFile, state);
			}

			this.migratingMonolithic = true;
			logger.info("Auto-migrating monolithic privilege configuration from {}", this.basePath.getAbsolutePath());
			Map<String, File> sources = monolithicFiles();
			List<String> sourceKeys = parseKeys(state.getProperty("sources"));
			verifyMigrationSources(state, sources, sourceKeys);

			File rolesXml = sources.get("roles");
			File groupsXml = sources.get("groups");
			File tokensXml = sources.get("tokens");
			File usersXml = sources.get("users");
			File sessionsXml = sources.get("sessions");
			List<String> migratedKeys = new ArrayList<>();

			if (sourceKeys.contains("roles")) {
				PrivilegeRolesSaxReader reader = new PrivilegeRolesSaxReader(this.verbose);
				XmlHelper.parseDocument(rolesXml, reader, this.verbose);
				assertUniqueMigrationFilenames(reader.getRoles().values().stream().map(Role::getName).toList(), "role");
				for (Role role : reader.getRoles().values())
					writeRoleXml(role);
				migratedKeys.add("roles");
			}

			if (sourceKeys.contains("groups")) {
				PrivilegeGroupsSaxReader reader = new PrivilegeGroupsSaxReader(this.verbose);
				XmlHelper.parseDocument(groupsXml, reader, this.verbose);
				assertUniqueMigrationFilenames(reader.getGroups().values().stream().map(Group::name).toList(), "group");
				for (Group group : reader.getGroups().values())
					writeGroupXml(group);
				migratedKeys.add("groups");
			}

			if (sourceKeys.contains("tokens")) {
				PrivilegeTokensSaxReader reader = new PrivilegeTokensSaxReader(this.verbose);
				XmlHelper.parseDocument(tokensXml, reader, this.verbose);
				assertUniqueMigrationFilenames(reader.getTokens().values().stream()
						.map(PersonalAccessToken::tokenId).toList(), "token");
				for (PersonalAccessToken token : reader.getTokens().values()) {
					writeTokenXml(token);
					if (token.lastUsed() != null)
						writeTokenState(token.tokenId(), token.lastUsed());
				}
				migratedKeys.add("tokens");
			}

			if (sourceKeys.contains("users")) {
				PrivilegeUsersSaxReader reader = new PrivilegeUsersSaxReader(this.caseInsensitiveUsername,
						this.verbose);
				XmlHelper.parseDocument(usersXml, reader, this.verbose);
				assertUniqueMigrationFilenames(reader.getUsersByUsername().values().stream()
						.map(User::getUserId).toList(), "user");
				for (User user : reader.getUsersByUsername().values()) {
					if (user.getExternalIdentity() != null && !this.externalIdentitiesEnabled)
						throw new PrivilegeException("External identities require external identity mode during migration");
					writeUserXml(user);
					if (!user.isHistoryEmpty())
						writeUserState(user.getUserId(), user.getHistory());
				}
				migratedKeys.add("users");
			}

			if (this.persistSessions && sourceKeys.contains("sessions")) {
				CertificateStubsSaxReader reader = new CertificateStubsSaxReader(sessionsXml);
				List<CertificateStub> stubs = reader.read();
				assertUniqueMigrationFilenames(stubs.stream().map(CertificateStub::getSessionId).toList(), "session");
				for (CertificateStub stub : stubs)
					writeSessionState(stub);
				migratedKeys.add("sessions");
			}

			state.setProperty("status", "converted");
			state.setProperty("migrated", String.join(",", migratedKeys));
			writePropertiesDurably(this.migrationStateFile, state);

			long end = System.currentTimeMillis();
			logger.info("Migrated monolithic privilege model in {}", formatMillisecondsDuration(end - start));
		} catch (Exception e) {
			if (e instanceof RuntimeException re)
				throw new PrivilegeException("Failed to auto-migrate monolithic configuration", re);
			throw new PrivilegeException("Failed to auto-migrate monolithic configuration", e);
		}
	}

	private void completeMonolithicMigration() {
		try {
			if (!this.migrationStateFile.isFile())
				return;
			Properties state = readProperties(this.migrationStateFile);
			if ("complete".equals(state.getProperty("status")))
				return;
			if (!"converted".equals(state.getProperty("status")))
				return;
			verifyMigrationBackup(state);
			XmlPersistenceSupport.forceDirectory(this.modelUsersDir.toPath().getParent());
			XmlPersistenceSupport.forceDirectory(this.stateUsersDir.toPath().getParent());
			XmlPersistenceSupport.forceDirectory(this.basePath.toPath());
			state.setProperty("status", "complete");
			writePropertiesDurably(this.migrationStateFile, state);
			deleteMigratedMonolithicSources(state);
			this.migratingMonolithic = false;
		} catch (Exception e) {
			throw new PrivilegeException("Failed to finalize recoverable monolithic migration", e);
		}
	}

	private void assertUniqueMigrationFilenames(List<String> identifiers, String type) {
		Set<String> names = new HashSet<>();
		for (String id : identifiers) {
			if (id == null || !names.add(FileHelper.toSafeFilename(id)))
				throw new PrivilegeException("Duplicate or missing sanitized " + type + " filename during migration");
		}
	}

	private Map<String, File> monolithicFiles() {
		Map<String, File> files = new LinkedHashMap<>();
		files.put("users", configuredMonolithicFile(PARAM_USERS_FILE, PARAM_USERS_FILE_DEF));
		files.put("groups", configuredMonolithicFile(PARAM_GROUPS_FILE, PARAM_GROUPS_FILE_DEF));
		files.put("roles", configuredMonolithicFile(PARAM_ROLES_FILE, PARAM_ROLES_FILE_DEF));
		files.put("tokens", configuredMonolithicFile(PARAM_TOKENS_FILE, PARAM_TOKENS_FILE_DEF));
		files.put("sessions", configuredMonolithicFile(PARAM_SESSIONS_FILE, PARAM_SESSIONS_FILE_DEF));
		return files;
	}

	private File configuredMonolithicFile(String parameter, String defaultName) {
		String name = this.parameterMap.getOrDefault(parameter, defaultName);
		File file = new File(name);
		return file.isAbsolute() ? file : new File(this.basePath, name);
	}

	private File createMonolithicBackup(Map<String, File> sources, List<String> sourceKeys) throws Exception {
		File backupRoot = new File(this.basePath, "monolithic-backups");
		Files.createDirectories(backupRoot.toPath());
		File backupDirectory = Files.createTempDirectory(backupRoot.toPath(), "migration-").toFile();
		Properties manifest = new Properties();
		for (String key : sourceKeys) {
			File source = sources.get(key);
			if (!source.isFile())
				throw new IOException("Monolithic source is not a regular file: " + source);
			String backupName = switch (key) {
				case "users" -> "PrivilegeUsers.xml";
				case "groups" -> "PrivilegeGroups.xml";
				case "roles" -> "PrivilegeRoles.xml";
				case "tokens" -> "PrivilegeTokens.xml";
				case "sessions" -> "PrivilegeSessions.xml";
				default -> throw new IllegalArgumentException("Unknown monolithic source key: " + key);
			};
			Path backupPath = backupDirectory.toPath().resolve(backupName);
			Files.copy(source.toPath(), backupPath, StandardCopyOption.COPY_ATTRIBUTES);
			XmlPersistenceSupport.forceFile(backupPath);
			if (Files.mismatch(source.toPath(), backupPath) != -1)
				throw new IOException("Monolithic source backup differs from its original: " + source);
			manifest.setProperty("source." + key, source.getCanonicalPath());
			manifest.setProperty("file." + key, backupName);
			manifest.setProperty("sha256." + key, sha256(backupPath));
		}
		manifest.setProperty("sources", String.join(",", sourceKeys));
		manifest.setProperty("complete", "true");
		writePropertiesDurably(new File(backupDirectory, "manifest.properties"), manifest);
		XmlPersistenceSupport.forceDirectory(backupDirectory.toPath());
		XmlPersistenceSupport.forceDirectory(backupRoot.toPath());
		return backupDirectory;
	}

	private void verifyMigrationBackup(Properties state) throws IOException {
		String backupValue = state.getProperty("backup");
		if (isEmpty(backupValue))
			throw new PrivilegeException("Migration state has no backup location");
		Path base = this.basePath.getCanonicalFile().toPath();
		Path backupRoot = base.resolve("monolithic-backups").toRealPath();
		Path backupDirectory = Path.of(backupValue).toRealPath();
		if (!backupRoot.startsWith(base) || !backupDirectory.startsWith(backupRoot)
				|| !Files.isDirectory(backupDirectory) || Files.isSymbolicLink(backupDirectory))
			throw new PrivilegeException("Migration backup is missing or outside the privilege store");
		Properties manifest = readProperties(backupDirectory.resolve("manifest.properties").toFile());
		if (!"true".equals(manifest.getProperty("complete")))
			throw new PrivilegeException("Migration backup is incomplete");
		for (String key : parseKeys(state.getProperty("sources"))) {
			String filename = manifest.getProperty("file." + key);
			String hash = manifest.getProperty("sha256." + key);
			if (isEmpty(filename) || isEmpty(hash))
				throw new PrivilegeException("Migration backup manifest is incomplete for " + key);
			Path backupFile = backupDirectory.resolve(filename);
			if (Path.of(filename).getNameCount() != 1 || !backupFile.toRealPath().startsWith(backupDirectory)
					|| !Files.isRegularFile(backupFile) || Files.isSymbolicLink(backupFile)
					|| !hash.equals(sha256(backupFile)))
				throw new PrivilegeException("Migration backup failed integrity verification for " + key);
		}
	}

	private void verifyMigrationSources(Properties state, Map<String, File> sources, List<String> sourceKeys)
			throws IOException {
		Path backupDirectory = Path.of(state.getProperty("backup"));
		Properties manifest = readProperties(backupDirectory.resolve("manifest.properties").toFile());
		for (String key : sourceKeys) {
			File sourceFile = sources.get(key);
			if (sourceFile == null || !sourceFile.isFile())
				throw new PrivilegeException("Monolithic source disappeared during migration: " + key);
			Path source = sourceFile.getCanonicalFile().toPath();
			if (!source.toString().equals(manifest.getProperty("source." + key)))
				throw new PrivilegeException("Monolithic source path changed during migration: " + key);
			String backupName = manifest.getProperty("file." + key);
			Path backup = backupDirectory.resolve(backupName);
			if (Files.mismatch(source, backup) != -1)
				throw new PrivilegeException("Monolithic source changed during migration: " + source);
		}
	}

	private void deleteMigratedMonolithicSources(Properties state) throws IOException {
		Properties manifest = readProperties(Path.of(state.getProperty("backup"), "manifest.properties").toFile());
		for (String key : parseKeys(state.getProperty("migrated"))) {
			String sourceName = manifest.getProperty("source." + key);
			String backupName = manifest.getProperty("file." + key);
			if (isEmpty(sourceName) || isEmpty(backupName))
				throw new PrivilegeException("Migration manifest is incomplete for source " + key);
			Path source = Path.of(sourceName);
			Path backup = Path.of(state.getProperty("backup"), backupName);
			if (!Files.exists(source))
				continue;
			if (Files.mismatch(source, backup) != -1)
				throw new PrivilegeException("Monolithic source changed after backup; refusing to delete " + source);
			Files.delete(source);
			XmlPersistenceSupport.forceDirectory(source.getParent());
		}
	}

	private List<String> parseKeys(String value) {
		if (isEmpty(value))
			return List.of();
		return Arrays.stream(value.split(",")).map(String::trim).filter(key -> !key.isEmpty()).toList();
	}

	private Properties readProperties(File file) throws IOException {
		Properties properties = new Properties();
		try (InputStream input = new BufferedInputStream(Files.newInputStream(file.toPath()))) {
			properties.load(input);
		}
		return properties;
	}

	private void writePropertiesDurably(File target, Properties properties) throws IOException {
		try {
			writeDurably(target, temporary -> {
				try (OutputStream output = new BufferedOutputStream(Files.newOutputStream(temporary.toPath()))) {
					properties.store(output, "Strolch privilege migration");
				}
			});
		} catch (IOException e) {
			throw e;
		} catch (Exception e) {
			throw new IOException("Failed to persist migration properties", e);
		}
	}

	private String sha256(Path file) throws IOException {
		try {
			MessageDigest digest = MessageDigest.getInstance("SHA-256");
			try (InputStream input = Files.newInputStream(file)) {
				byte[] buffer = new byte[8192];
				int read;
				while ((read = input.read(buffer)) != -1)
					digest.update(buffer, 0, read);
			}
			return HexFormat.of().formatHex(digest.digest());
		} catch (NoSuchAlgorithmException e) {
			throw new IllegalStateException("SHA-256 is unavailable", e);
		}
	}

	private void writeDurably(File targetFile, ThrowingConsumer<File> writer) throws Exception {
		XmlPersistenceSupport.writeDurably(targetFile, writer,
				(parent, target) -> Files.createTempFile(parent, target.getFileName() + ".", ".tmp"),
				"Per-element persistence requires an atomic file move");
	}

	private void writePersistedFile(File targetFile, ThrowingConsumer<File> writer) throws Exception {
		assertStoreOpen();
		try {
			if (this.externalIdentitiesEnabled || this.migratingMonolithic)
				writeDurably(targetFile, writer);
			else
				writeAtomically(targetFile, writer);
		} catch (Exception e) {
			if (this.externalIdentitiesEnabled)
				this.storageFailed = true;
			throw e;
		}
	}

	private void deletePersistedFile(File targetFile, String failureMessage) throws IOException {
		assertStoreOpen();
		try {
			if (!Files.deleteIfExists(targetFile.toPath()))
				return;
			if (this.externalIdentitiesEnabled)
				XmlPersistenceSupport.forceDirectory(targetFile.toPath().getParent());
		} catch (IOException e) {
			if (this.externalIdentitiesEnabled)
				this.storageFailed = true;
			throw new IOException(failureMessage, e);
		}
	}

	private void writeUserXml(User user) throws Exception {
		File targetFile = new File(this.modelUsersDir, FileHelper.toSafeFilename(user.getUserId()) + ".xml");
		User staticUser = user.withHistory(UserHistory.EMPTY);
		writePersistedFile(targetFile, tmpFile -> new PrivilegeUsersSaxWriter(List.of(staticUser), tmpFile).write());
	}

	private void persistIdentityReservations() {
		List<ExternalIdentityReservation> reservations = this.identityReservations.entrySet().stream()
				.map(entry -> new ExternalIdentityReservation(entry.getKey(), entry.getValue())).toList();
		try {
			writePersistedFile(this.identityReservationsFile,
					tmpFile -> new PrivilegeUsersSaxWriter(List.of(), reservations, tmpFile).write());
		} catch (Exception e) {
			throw new PrivilegeException("Failed to persist external identity reservations", e);
		}
	}

	private void writeTokenXml(PersonalAccessToken token) throws Exception {
		File targetFile = new File(this.modelTokensDir, FileHelper.toSafeFilename(token.tokenId()) + ".xml");
		PersonalAccessToken staticToken = token.withLastUsed(null);
		writePersistedFile(targetFile, tmpFile -> new PrivilegeTokensSaxWriter(List.of(staticToken), tmpFile).write());
	}

	private void writeRoleXml(Role role) throws Exception {
		File targetFile = new File(this.modelRolesDir, FileHelper.toSafeFilename(role.getName()) + ".xml");
		writePersistedFile(targetFile, tmpFile -> new PrivilegeRolesSaxWriter(List.of(role), tmpFile).write());
	}

	private void writeGroupXml(Group group) throws Exception {
		File targetFile = new File(this.modelGroupsDir, FileHelper.toSafeFilename(group.name()) + ".xml");
		writePersistedFile(targetFile, tmpFile -> new PrivilegeGroupsSaxWriter(List.of(group), tmpFile).write());
	}

	private void writeUserState(String userId, UserHistory history) throws Exception {
		File targetFile = new File(this.stateUsersDir, FileHelper.toSafeFilename(userId) + PROPERTIES_SUFFIX);
		if (history == null || history.isEmpty()) {
			deletePersistedFile(targetFile, "Failed to delete user state file: " + targetFile);
			return;
		}

		writePersistedFile(targetFile, tmpFile -> {
			Properties props = new Properties();
			if (!history.isFirstLoginEmpty())
				props.setProperty(PROP_FIRST_LOGIN, ISO8601.toString(history.getFirstLogin()));
			if (!history.isLastLoginEmpty())
				props.setProperty(PROP_LAST_LOGIN, ISO8601.toString(history.getLastLogin()));
			if (!history.isLastPasswordChangeEmpty())
				props.setProperty(PROP_LAST_PASSWORD_CHANGE, ISO8601.toString(history.getLastPasswordChange()));

			try (OutputStream out = new BufferedOutputStream(Files.newOutputStream(tmpFile.toPath()))) {
				props.store(out, "Strolch User Runtime State");
			}
		});
	}

	private void writeTokenState(String tokenId, ZonedDateTime lastUsed) throws Exception {
		File targetFile = new File(this.stateTokensDir, FileHelper.toSafeFilename(tokenId) + PROPERTIES_SUFFIX);
		if (lastUsed == null) {
			deletePersistedFile(targetFile, "Failed to delete token state file: " + targetFile);
			return;
		}

		writePersistedFile(targetFile, tmpFile -> {
			Properties props = new Properties();
			props.setProperty(PROP_LAST_USED, ISO8601.toString(lastUsed));
			try (OutputStream out = new BufferedOutputStream(Files.newOutputStream(tmpFile.toPath()))) {
				props.store(out, "Strolch Token Runtime State");
			}
		});
	}

	private void deleteUserFiles(String userId) {
		File userXml = new File(this.modelUsersDir, FileHelper.toSafeFilename(userId) + ".xml");
		try {
			deletePersistedFile(userXml, "Failed to delete user file: " + userXml);
		} catch (IOException e) {
			throw new PrivilegeException("Failed to delete user file: " + userXml, e);
		}
		File userState = new File(this.stateUsersDir, FileHelper.toSafeFilename(userId) + PROPERTIES_SUFFIX);
		try {
			deletePersistedFile(userState, "Failed to delete user file: " + userState);
		} catch (IOException e) {
			throw new PrivilegeException("Failed to delete user file: " + userState, e);
		}
	}

	private void deleteRoleFile(String roleName) {
		File roleXml = new File(this.modelRolesDir, FileHelper.toSafeFilename(roleName) + ".xml");
		try {
			deletePersistedFile(roleXml, "Failed to delete role file: " + roleXml);
		} catch (IOException e) {
			throw new PrivilegeException("Failed to delete role file: " + roleXml, e);
		}
	}

	private void deleteGroupFile(String groupName) {
		File groupXml = new File(this.modelGroupsDir, FileHelper.toSafeFilename(groupName) + ".xml");
		try {
			deletePersistedFile(groupXml, "Failed to delete group file: " + groupXml);
		} catch (IOException e) {
			throw new PrivilegeException("Failed to delete group file: " + groupXml, e);
		}
	}

	private void deleteTokenFiles(String tokenId) {
		File tokenXml = new File(this.modelTokensDir, FileHelper.toSafeFilename(tokenId) + ".xml");
		try {
			deletePersistedFile(tokenXml, "Failed to delete token file: " + tokenXml);
		} catch (IOException e) {
			throw new PrivilegeException("Failed to delete token file: " + tokenXml, e);
		}
		File tokenState = new File(this.stateTokensDir, FileHelper.toSafeFilename(tokenId) + PROPERTIES_SUFFIX);
		try {
			deletePersistedFile(tokenState, "Failed to delete token state file: " + tokenState);
		} catch (IOException e) {
			throw new PrivilegeException("Failed to delete token state file: " + tokenState, e);
		}
	}

	private UserHistory readUserState(String userId) {
		File targetFile = new File(this.stateUsersDir, FileHelper.toSafeFilename(userId) + PROPERTIES_SUFFIX);
		if (!targetFile.exists())
			return null;

		Properties props = new Properties();
		try (InputStream in = new BufferedInputStream(Files.newInputStream(targetFile.toPath()))) {
			props.load(in);
		} catch (IOException e) {
			throw new PrivilegeException("Failed to read user state from " + targetFile.getAbsolutePath(), e);
		}

		String firstLoginS = props.getProperty(PROP_FIRST_LOGIN);
		String lastLoginS = props.getProperty(PROP_LAST_LOGIN);
		String lastPasswordChangeS = props.getProperty(PROP_LAST_PASSWORD_CHANGE);

		ZonedDateTime firstLogin = isEmpty(firstLoginS) ? EMPTY_VALUE_ZONED_DATE : ISO8601.parseToZdt(firstLoginS);
		ZonedDateTime lastLogin = isEmpty(lastLoginS) ? EMPTY_VALUE_ZONED_DATE : ISO8601.parseToZdt(lastLoginS);
		ZonedDateTime lastPasswordChange = isEmpty(lastPasswordChangeS) ? EMPTY_VALUE_ZONED_DATE :
				ISO8601.parseToZdt(lastPasswordChangeS);

		return new UserHistory(firstLogin, lastLogin, lastPasswordChange);
	}

	private ZonedDateTime readTokenState(String tokenId) {
		File targetFile = new File(this.stateTokensDir, FileHelper.toSafeFilename(tokenId) + PROPERTIES_SUFFIX);
		if (!targetFile.exists())
			return null;

		Properties props = new Properties();
		try (InputStream in = new BufferedInputStream(Files.newInputStream(targetFile.toPath()))) {
			props.load(in);
		} catch (IOException e) {
			throw new PrivilegeException("Failed to read token state from " + targetFile.getAbsolutePath(), e);
		}

		String lastUsedS = props.getProperty(PROP_LAST_USED);
		return isEmpty(lastUsedS) ? null : ISO8601.parseToZdt(lastUsedS);
	}

	private void writeSessionState(Certificate cert) {
		writeSessionState(new CertificateStub(cert));
	}

	private void writeSessionState(CertificateStub cert) {
		File targetFile = new File(this.stateSessionsDir,
				FileHelper.toSafeFilename(cert.getSessionId()) + PROPERTIES_SUFFIX);
		try {
			writePersistedFile(targetFile, tmpFile -> {
				Properties props = new Properties();
				props.setProperty(PROP_SESSION_ID, cert.getSessionId());
				if (cert.getUserId() != null) {
					props.setProperty(PROP_USER_ID, cert.getUserId());
					props.setProperty(PROP_AUTHORIZATION_VERSION, String.valueOf(cert.getAuthorizationVersion()));
				}
				props.setProperty(PROP_USERNAME, cert.getUsername());
				props.setProperty(PROP_USAGE, cert.getUsage().name());
				props.setProperty(PROP_AUTH_TOKEN, cert.getAuthTokenCrypt().buildPasswordString());
				props.setProperty(PROP_SOURCE, cert.getSource());
				props.setProperty(PROP_LOCALE, cert.getLocale().toLanguageTag());
				props.setProperty(PROP_LOGIN_TIME, ISO8601.toString(cert.getLoginTime()));
				props.setProperty(PROP_LAST_ACCESS, ISO8601.toString(cert.getLastAccess()));
				props.setProperty(PROP_KEEP_ALIVE, String.valueOf(cert.isKeepAlive()));

				try (OutputStream out = new BufferedOutputStream(Files.newOutputStream(tmpFile.toPath()))) {
					props.store(out, "Strolch Session Runtime State");
				}
			});
		} catch (Exception e) {
			if (e instanceof RuntimeException re)
				throw re;
			throw new PrivilegeException("Failed to write session state for " + cert.getSessionId(), e);
		}
	}

	private void deleteSessionFile(String sessionId) {
		File sessionState = new File(this.stateSessionsDir, FileHelper.toSafeFilename(sessionId) + PROPERTIES_SUFFIX);
		try {
			deletePersistedFile(sessionState, "Failed to durably delete session state file: " + sessionState);
		} catch (IOException e) {
			throw new PrivilegeException("Failed to durably delete session state file: " + sessionState, e);
		}
	}

	private CertificateStub readSessionState(File targetFile) {
		Properties props = new Properties();
		try (InputStream in = new BufferedInputStream(Files.newInputStream(targetFile.toPath()))) {
			props.load(in);
		} catch (IOException e) {
			logger.error("Failed to read session state from {}", targetFile.getAbsolutePath(), e);
			return null;
		}

		String sessionId = props.getProperty(PROP_SESSION_ID);
		String userId = props.getProperty(PROP_USER_ID);
		String authorizationVersionS = props.getProperty(PROP_AUTHORIZATION_VERSION);
		String username = props.getProperty(PROP_USERNAME);
		String usageS = props.getProperty(PROP_USAGE);
		String authTokenS = props.getProperty(PROP_AUTH_TOKEN);
		String source = props.getProperty(PROP_SOURCE);
		String localeS = props.getProperty(PROP_LOCALE);
		String loginTimeS = props.getProperty(PROP_LOGIN_TIME);
		String lastAccessS = props.getProperty(PROP_LAST_ACCESS);
		String keepAliveS = props.getProperty(PROP_KEEP_ALIVE);

		if (isEmpty(sessionId) || isEmpty(username) || isEmpty(authTokenS) || isEmpty(loginTimeS) || isEmpty(
				lastAccessS)) {
			logger.warn("Corrupted session state file at {}", targetFile.getAbsolutePath());
			return null;
		}

		Usage usage = isEmpty(usageS) ? Usage.SET_PASSWORD : Usage.valueOf(usageS);
		Locale locale = isEmpty(localeS) ? Locale.getDefault() : Locale.forLanguageTag(localeS);
		ZonedDateTime loginTime = ISO8601.parseToZdt(loginTimeS);
		ZonedDateTime lastAccess = ISO8601.parseToZdt(lastAccessS);
		boolean keepAlive = Boolean.parseBoolean(keepAliveS);
		authTokenS = authTokenS.trim();
		PasswordCrypt authTokenCrypt = authTokenS.startsWith("$") ? PasswordCrypt.parse(authTokenS) :
				PasswordCrypt.parse(authTokenS, null);
		long authorizationVersion = isEmpty(authorizationVersionS) ? -1 : Long.parseLong(authorizationVersionS);

		return new CertificateStub(usage, sessionId, userId, authorizationVersion, username, authTokenCrypt, source,
				locale, loginTime, lastAccess, keepAlive);
	}
}
