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

import li.strolch.privilege.base.PrivilegeException;
import li.strolch.privilege.helper.XmlConstants;
import li.strolch.privilege.model.Certificate;
import li.strolch.privilege.model.Group;
import li.strolch.privilege.model.UserState;
import li.strolch.privilege.model.internal.ExternalIdentity;
import li.strolch.privilege.model.internal.PersonalAccessToken;
import li.strolch.privilege.model.internal.Role;
import li.strolch.privilege.model.internal.User;
import li.strolch.privilege.model.internal.ExternalIdentityBinding;
import li.strolch.privilege.model.internal.ExternalIdentityReservation;
import li.strolch.privilege.xml.*;
import li.strolch.privilege.xml.CertificateStubsSaxReader.CertificateStub;
import li.strolch.utils.ThrowingConsumer;
import li.strolch.utils.dbc.DBC;
import li.strolch.utils.helper.XmlHelper;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import javax.xml.stream.XMLStreamException;
import java.io.File;
import java.io.IOException;
import java.nio.channels.FileChannel;
import java.nio.channels.FileLock;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.time.ZonedDateTime;
import java.util.*;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.TimeUnit;

import static java.lang.Boolean.parseBoolean;
import static java.text.MessageFormat.format;
import static li.strolch.privilege.handler.PrivilegeHandler.PARAM_CASE_INSENSITIVE_USERNAME;
import static li.strolch.privilege.helper.XmlConstants.*;
import static li.strolch.utils.helper.FileHelper.writeAtomically;
import static li.strolch.utils.helper.StringHelper.formatNanoDuration;
import static li.strolch.utils.helper.StringHelper.isEmpty;

/**
 * {@link PersistenceHandler} implementation which reads the configuration from XML files. These configuration is passed
 * in {@link #initialize(Map)}
 *
 * @author Robert von Burg <eitch@eitchnet.ch>
 */
public class XmlPersistenceHandler implements PersistenceHandler {

	protected static final Logger logger = LoggerFactory.getLogger(XmlPersistenceHandler.class);

	private final Map<String, User> usersByUsername;
	private final Map<String, User> usersById;
	private final Map<ExternalIdentityBinding, String> identityReservations;
	private final Map<String, Group> groups;
	private final Map<String, Role> roles;
	private final Map<String, PersonalAccessToken> tokens;
	private final Map<String, CertificateStub> sessions;

	private boolean usersDirty;
	private boolean groupsDirty;
	private boolean rolesDirty;
	private boolean tokensDirty;
	private boolean sessionsDirty;

	private Map<String, String> parameterMap;
	private boolean verbose;

	private File usersPath;
	private File groupsPath;
	private File rolesPath;
	private File tokensPath;
	private File sessionsPath;

	private boolean caseInsensitiveUsername;
	private boolean persistSessions;
	private boolean externalIdentitiesEnabled;
	private volatile boolean externalIdentityStorageFailed;
	private final List<XmlPersistenceSupport.StoreLock> storeLocks;
	private boolean closed;
	private FileChannel externalIdentityLockChannel;
	private FileLock externalIdentityLock;

	public XmlPersistenceHandler() {
		this.roles = new ConcurrentHashMap<>();
		this.groups = new ConcurrentHashMap<>();
		this.usersByUsername = new ConcurrentHashMap<>();
		this.usersById = new ConcurrentHashMap<>();
		this.identityReservations = new HashMap<>();
		this.tokens = new ConcurrentHashMap<>();
		this.sessions = new ConcurrentHashMap<>();
		this.storeLocks = new ArrayList<>();
	}

	@Override
	public Map<String, String> getParameterMap() {
		return this.parameterMap;
	}

	@Override
	public List<User> getAllUsers() {
		assertStoreOpen();
		synchronized (this.usersByUsername) {
			return new LinkedList<>(this.usersByUsername.values());
		}
	}

	@Override
	public List<Group> getAllGroups() {
		assertStoreOpen();
		synchronized (this.groups) {
			return new LinkedList<>(this.groups.values());
		}
	}

	@Override
	public List<Role> getAllRoles() {
		assertStoreOpen();
		synchronized (this.roles) {
			return new LinkedList<>(this.roles.values());
		}
	}

	@Override
	public List<PersonalAccessToken> getAllAccessTokens() {
		assertStoreOpen();
		synchronized (this.tokens) {
			return new LinkedList<>(this.tokens.values());
		}
	}

	@Override
	public boolean hasUser(String username) {
		assertStoreOpen();
		return this.usersByUsername.containsKey(evaluateUsername(username));
	}

	@Override
	public User getUser(String username) {
		assertStoreOpen();
		return this.usersByUsername.get(evaluateUsername(username));
	}

	@Override
	public User getUserById(String userId) {
		assertStoreOpen();
		return this.usersById.get(userId);
	}

	@Override
	public synchronized User getUserByIdentityBinding(ExternalIdentityBinding binding) {
		assertExternalIdentitiesEnabled();
		DBC.PRE.assertNotNull("binding must not be null", binding);
		return findUserByIdentityBinding(binding);
	}

	@Override
	public synchronized ExternalIdentityReservation getIdentityReservation(ExternalIdentityBinding binding) {
		assertExternalIdentitiesEnabled();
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
		assertExternalIdentitiesEnabled();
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
		boolean newReservation = reservedOwner == null;
		if (newReservation)
			this.identityReservations.put(binding, userId);
		this.usersByUsername.put(evaluateUsername(existing.getUsername()), updated);
		this.usersById.put(userId, updated);
		this.usersDirty = true;
		try {
			writeUsersFile();
			return updated;
		} catch (RuntimeException e) {
			this.usersByUsername.put(evaluateUsername(existing.getUsername()), existing);
			this.usersById.put(userId, existing);
			if (newReservation)
				this.identityReservations.remove(binding, userId);
			this.usersDirty = true;
			throw e;
		}
	}

	@Override
	public synchronized User unlinkLocalIdentity(String userId, ExternalIdentityBinding binding) {
		assertExternalIdentitiesEnabled();
		DBC.PRE.assertNotEmpty("userId must not be empty", userId);
		DBC.PRE.assertNotNull("binding must not be null", binding);
		User existing = this.usersById.get(userId);
		if (existing == null || !existing.getLocalIdentityBindings().contains(binding))
			throw new IllegalArgumentException("The local identity binding does not belong to this user");
		String reservedOwner = this.identityReservations.get(binding);
		if (reservedOwner != null && !reservedOwner.equals(userId))
			throw new IllegalStateException("The external identity reservation belongs to another user");

		Set<ExternalIdentityBinding> bindings = new HashSet<>(existing.getLocalIdentityBindings());
		bindings.remove(binding);
		User updated = existing.withLocalIdentityBindings(bindings)
				.withAuthorizationVersion(existing.getAuthorizationVersion() + 1);
		boolean newReservation = reservedOwner == null;
		if (newReservation)
			this.identityReservations.put(binding, userId);
		this.usersByUsername.put(evaluateUsername(existing.getUsername()), updated);
		this.usersById.put(userId, updated);
		this.usersDirty = true;
		try {
			writeUsersFile();
			return updated;
		} catch (RuntimeException e) {
			this.usersByUsername.put(evaluateUsername(existing.getUsername()), existing);
			this.usersById.put(userId, existing);
			if (newReservation)
				this.identityReservations.remove(binding, userId);
			this.usersDirty = true;
			throw e;
		}
	}

	@Override
	public synchronized void releaseIdentityReservation(ExternalIdentityBinding binding, String expectedOwnerUserId) {
		assertExternalIdentitiesEnabled();
		DBC.PRE.assertNotNull("binding must not be null", binding);
		DBC.PRE.assertNotEmpty("expectedOwnerUserId must not be empty", expectedOwnerUserId);
		String ownerUserId = this.identityReservations.get(binding);
		if (!expectedOwnerUserId.equals(ownerUserId))
			throw new IllegalStateException("The external identity reservation owner does not match");
		if (findUserByIdentityBinding(binding) != null)
			throw new IllegalStateException("An active external identity binding cannot be released");

		this.identityReservations.remove(binding);
		this.usersDirty = true;
		try {
			writeUsersFile();
		} catch (RuntimeException e) {
			this.identityReservations.put(binding, ownerUserId);
			this.usersDirty = true;
			throw e;
		}
	}

	@Override
	public Group getGroup(String groupName) {
		assertStoreOpen();
		return this.groups.get(groupName);
	}

	@Override
	public Role getRole(String roleName) {
		assertStoreOpen();
		return this.roles.get(roleName);
	}

	@Override
	public synchronized User removeUserById(String userId) {
		assertStoreOpen();
		User user = this.usersById.remove(userId);
		if (user != null) {
			this.usersByUsername.remove(evaluateUsername(user.getUsername()));
			this.usersDirty = true;
		}
		return user;
	}

	@Override
	public Group removeGroup(String groupName) {
		assertStoreOpen();
		synchronized (this.groups) {
			Group group = this.groups.remove(groupName);
			if (group != null)
				this.groupsDirty = true;
			return group;
		}
	}

	@Override
	public Role removeRole(String roleName) {
		assertStoreOpen();
		synchronized (this.roles) {
			Role role = this.roles.remove(roleName);
			if (role != null)
				this.rolesDirty = true;
			return role;
		}
	}

	@Override
	public synchronized void addUser(User user) {
		assertStoreOpen();
		if (user.getExternalIdentity() != null)
			throw new UnsupportedOperationException(
					"External identities must be created with createOrResolveExternalIdentity");
		if (!user.getLocalIdentityBindings().isEmpty())
			throw new UnsupportedOperationException("Local external identity bindings must use linkLocalIdentity");
		DBC.PRE.assertNotEmpty("userId must not be empty for user " + user.username(), user.userId());
		String username = evaluateUsername(user.getUsername());
		if (this.usersByUsername.containsKey(username))
			throw new IllegalStateException(format("The user with username {0} already exists!", user.getUsername()));
		if (this.usersById.containsKey(user.getUserId()))
			throw new IllegalStateException(format("The user with user ID {0} already exists!", user.getUsername()));
		this.usersByUsername.put(username, user);
		this.usersById.put(user.getUserId(), user);
		this.usersDirty = true;
	}

	@Override
	public synchronized void replaceUser(User user) {
		assertStoreOpen();
		DBC.PRE.assertNotEmpty("userId must not be empty for user " + user.username(), user.userId());
		String username = evaluateUsername(user.getUsername());
		if (!this.usersByUsername.containsKey(username))
			throw new IllegalStateException(
					format("The user with username {0} can not be replaced as it does not exist!", user.getUsername()));
		if (!this.usersById.containsKey(user.getUserId()))
			throw new IllegalStateException(
					format("The user with user ID {0} can not be replaced as it does not exist!", user.getUserId()));
		User existingUser = this.usersByUsername.get(username);
		if (!existingUser.getUserId().equals(user.getUserId()))
			throw new IllegalStateException(
					format("Existing user ID {0} differs from new user ID {1}. User ID change is not possible!",
							existingUser.getUserId(), user.getUserId()));
		if (!Objects.equals(existingUser.getExternalIdentity(), user.getExternalIdentity()))
			throw new IllegalArgumentException(
					"External identity bindings and controls must use the dedicated update API");
		if (!Objects.equals(existingUser.getLocalIdentityBindings(), user.getLocalIdentityBindings()))
			throw new IllegalArgumentException("Local external identity bindings must use the dedicated update API");
		ExternalIdentityPersistenceSupport.validateEffectiveAccess(user);
		if (existingUser.getExternalIdentity() != null && hasAuthorizationChanges(existingUser, user))
			user = user.withAuthorizationVersion(existingUser.getAuthorizationVersion() + 1);
		this.usersByUsername.put(username, user);
		this.usersById.put(user.getUserId(), user);
		this.usersDirty = true;
	}

	@Override
	public synchronized boolean updateUserState(User user) {
		assertStoreOpen();
		DBC.PRE.assertNotNull("user may not be null", user);
		DBC.PRE.assertNotEmpty("userId must not be empty for user " + user.username(), user.userId());
		String username = evaluateUsername(user.getUsername());
		User existingUser = this.usersByUsername.get(username);
		if (existingUser == null || !existingUser.getUserId().equals(user.getUserId()))
			return false;
		if (!Objects.equals(existingUser.getExternalIdentity(), user.getExternalIdentity()))
			throw new IllegalArgumentException(
					"External identity bindings and controls must use the dedicated update API");
		if (!Objects.equals(existingUser.getLocalIdentityBindings(), user.getLocalIdentityBindings()))
			throw new IllegalArgumentException("Local external identity bindings must use the dedicated update API");
		ExternalIdentityPersistenceSupport.validateEffectiveAccess(user);
		if (existingUser.getExternalIdentity() != null && hasAuthorizationChanges(existingUser, user))
			user = user.withAuthorizationVersion(existingUser.getAuthorizationVersion() + 1);
		this.usersByUsername.put(username, user);
		this.usersById.put(user.getUserId(), user);
		this.usersDirty = true;
		return true;
	}

	@Override
	public synchronized User createOrResolveExternalIdentity(User candidate) {
		assertStoreOpen();
		assertExternalIdentitiesEnabled();
		DBC.PRE.assertNotNull("candidate must not be null", candidate);
		ExternalIdentity identity = candidate.getExternalIdentity();
		DBC.PRE.assertNotNull("candidate must have an external identity", identity);
		ExternalIdentityPersistenceSupport.validateNewCandidate(candidate);

		ExternalIdentityBinding binding = new ExternalIdentityBinding(identity.issuer(), identity.subject());
		User existingIdentity = findUserByIdentityBinding(binding);
		if (existingIdentity != null) {
			if (existingIdentity.getExternalIdentity() == null)
				throw new IllegalStateException("The external identity is linked to a local user");
			if (existingIdentity.getUserState() != UserState.REMOTE || existingIdentity.getExternalIdentity().blocked())
				throw new IllegalStateException("The external identity is disabled or blocked");
			return existingIdentity;
		}
		if (this.identityReservations.containsKey(binding))
			throw new IllegalStateException("The external identity is reserved and cannot be provisioned automatically");

		String username = evaluateUsername(candidate.getUsername());
		if (this.usersByUsername.containsKey(username))
			throw new IllegalStateException("The external identity username is already assigned");

		String userId = UUID.randomUUID().toString();
		User created = candidate.withUserId(userId);
		if (this.usersById.containsKey(userId))
			throw new IllegalStateException("Generated external identity user ID already exists");

		this.identityReservations.put(binding, userId);
		this.usersByUsername.put(username, created);
		this.usersById.put(userId, created);
		this.usersDirty = true;
		try {
			writeUsersFile();
			return created;
		} catch (RuntimeException e) {
			this.usersByUsername.remove(username, created);
			this.usersById.remove(userId, created);
			this.identityReservations.remove(binding, userId);
			this.usersDirty = true;
			throw e;
		}
	}

	@Override
	public synchronized User updateExternalIdentity(String userId, ExternalIdentity externalIdentity) {
		assertStoreOpen();
		assertExternalIdentitiesEnabled();
		DBC.PRE.assertNotEmpty("userId must not be empty", userId);
		DBC.PRE.assertNotNull("externalIdentity must not be null", externalIdentity);

		User existing = this.usersById.get(userId);
		if (existing == null || existing.getExternalIdentity() == null || !existing
				.getExternalIdentity()
				.hasSameBinding(externalIdentity))
			throw new IllegalArgumentException("External identity binding does not match the stored user");
		if (existing.getUserState() != UserState.REMOTE)
			throw new IllegalStateException("External identity user is not in REMOTE state");
		externalIdentity = externalIdentity
				.withMappedGroups(existing.getExternalIdentity().mappedGroups())
				.withMappedRoles(existing.getExternalIdentity().mappedRoles());

		if (existing.getExternalIdentity().equals(externalIdentity)) {
			ExternalIdentityPersistenceSupport.withEffectiveAccess(existing, externalIdentity, this.groups,
					this.groups::get, this.roles, this.roles::containsKey, false);
			return existing;
		}

		User updated = ExternalIdentityPersistenceSupport.withEffectiveAccess(existing, externalIdentity, this.groups,
				this.groups::get, this.roles, this.roles::containsKey, true);
		this.usersByUsername.put(evaluateUsername(existing.getUsername()), updated);
		this.usersById.put(userId, updated);
		this.usersDirty = true;
		try {
			writeUsersFile();
			return updated;
		} catch (RuntimeException e) {
			this.usersByUsername.put(evaluateUsername(existing.getUsername()), existing);
			this.usersById.put(userId, existing);
			this.usersDirty = true;
			throw e;
		}
	}

	@Override
	public synchronized User applyExternalIdentityRoles(String userId, Set<String> mappedRoles) {
		assertStoreOpen();
		assertExternalIdentitiesEnabled();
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
		assertStoreOpen();
		assertExternalIdentitiesEnabled();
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

		this.usersByUsername.put(evaluateUsername(existing.getUsername()), updated);
		this.usersById.put(userId, updated);
		this.usersDirty = true;
		try {
			writeUsersFile();
			return updated;
		} catch (RuntimeException e) {
			this.usersByUsername.put(evaluateUsername(existing.getUsername()), existing);
			this.usersById.put(userId, existing);
			this.usersDirty = true;
			throw e;
		}
	}

	private boolean hasAuthorizationChanges(User existing, User replacement) {
		return existing.getUserState() != replacement.getUserState() || !existing
				.getRoles()
				.equals(replacement.getRoles()) || !existing.getGroups().equals(replacement.getGroups());
	}

	private void assertExternalIdentitiesEnabled() {
		assertStoreOpen();
		if (!this.externalIdentitiesEnabled
				|| this.externalIdentityLock == null
				|| !this.externalIdentityLock.isValid())
			throw new UnsupportedOperationException(
					"External identities require exclusive XML-store mode via " + PARAM_EXTERNAL_IDENTITIES_ENABLED);
	}

	private void assertStoreOpen() {
		if (this.closed || this.storeLocks.stream().anyMatch(storeLock -> !storeLock.lock().isValid()))
			throw new IllegalStateException("The XML persistence store is not open or its lock is no longer valid");
		if (this.externalIdentitiesEnabled && this.externalIdentityStorageFailed)
			throw new IllegalStateException(
					"External-identity XML persistence is unavailable after an uncertain user-file write");
	}

	@Override
	public void addGroup(Group group) {
		assertStoreOpen();
		synchronized (this.groups) {
			if (this.groups.containsKey(group.name()))
				throw new IllegalStateException(format("The group {0} already exists!", group.name()));
			this.groups.put(group.name(), group);
			this.groupsDirty = true;
		}
	}

	@Override
	public void replaceGroup(Group group) {
		assertStoreOpen();
		synchronized (this.groups) {
			if (!this.groups.containsKey(group.name()))
				throw new IllegalStateException(
						format("The group {0} can not be replaced as it does not exist!", group.name()));
			this.groups.put(group.name(), group);
			this.groupsDirty = true;
		}
	}

	@Override
	public void addRole(Role role) {
		assertStoreOpen();
		synchronized (this.roles) {
			if (this.roles.containsKey(role.getName()))
				throw new IllegalStateException(format("The role {0} already exists!", role.getName()));
			this.roles.put(role.getName(), role);
			this.rolesDirty = true;
		}
	}

	@Override
	public void replaceRole(Role role) {
		assertStoreOpen();
		synchronized (this.roles) {
			if (!this.roles.containsKey(role.getName()))
				throw new IllegalStateException(
						format("The role {0} can not be replaced as it does not exist!", role.getName()));
			this.roles.put(role.getName(), role);
			this.rolesDirty = true;
		}
	}

	@Override
	public PersonalAccessToken getAccessToken(String tokenId) {
		assertStoreOpen();
		return this.tokens.get(tokenId);
	}

	@Override
	public void addAccessToken(PersonalAccessToken accessToken) {
		assertStoreOpen();
		synchronized (this.tokens) {
			if (this.tokens.containsKey(accessToken.tokenId()))
				throw new IllegalStateException(format("The access token {0} already exists!", accessToken.tokenId()));
			this.tokens.put(accessToken.tokenId(), accessToken);
			this.tokensDirty = true;
		}
	}

	@Override
	public PersonalAccessToken removeAccessToken(String tokenId) {
		assertStoreOpen();
		synchronized (this.tokens) {
			PersonalAccessToken token = this.tokens.remove(tokenId);
			if (token != null)
				this.tokensDirty = true;
			return token;
		}
	}

	@Override
	public boolean updateAccessTokenLastUsed(String tokenId, ZonedDateTime lastUsed) {
		assertStoreOpen();
		synchronized (this.tokens) {
			PersonalAccessToken updated = this.tokens.computeIfPresent(tokenId,
					(_, token) -> token.withLastUsed(lastUsed));
			if (updated != null) {
				this.tokensDirty = true;
				return true;
			}
			return false;
		}
	}

	@Override
	public List<PersonalAccessToken> getAccessTokensForUser(String username) {
		assertStoreOpen();
		synchronized (this.tokens) {
			return this.tokens.values().stream().filter(t -> t.username().equals(username)).toList();
		}
	}

	@Override
	public List<CertificateStub> getAllSessions() {
		assertStoreOpen();
		if (!this.persistSessions)
			return List.of();
		synchronized (this.sessions) {
			return new LinkedList<>(this.sessions.values());
		}
	}

	@Override
	public void addSession(Certificate certificate) {
		upsertSession(certificate);
	}

	@Override
	public void updateSession(Certificate certificate) {
		upsertSession(certificate);
	}

	private void upsertSession(Certificate certificate) {
		assertStoreOpen();
		if (!this.persistSessions)
			return;
		synchronized (this.sessions) {
			this.sessions.put(certificate.getSessionId(), new CertificateStub(certificate));
			this.sessionsDirty = true;
		}
	}

	@Override
	public void removeSession(String sessionId) {
		assertStoreOpen();
		if (!this.persistSessions)
			return;
		synchronized (this.sessions) {
			if (this.sessions.remove(sessionId) != null)
				this.sessionsDirty = true;
		}
	}

	/**
	 * Initializes this {@link XmlPersistenceHandler} by reading the following parameters:
	 * <ul>
	 * <li>{@link XmlConstants#PARAM_BASE_PATH}</li>
	 * <li>{@link XmlConstants#PARAM_USERS_FILE}</li>
	 * <li>{@link XmlConstants#PARAM_GROUPS_FILE}</li>
	 * <li>{@link XmlConstants#PARAM_ROLES_FILE}</li>
	 * <li>{@link XmlConstants#PARAM_TOKENS_FILE}</li>
	 * <li>{@link XmlConstants#PARAM_SESSIONS_FILE}</li>
	 * </ul>
	 */
	@Override
	public void initialize(Map<String, String> paramsMap) {
		if (this.closed || !this.storeLocks.isEmpty())
			throw new IllegalStateException("An XML persistence handler can only be initialized once");
		this.parameterMap = Map.copyOf(paramsMap);
		this.verbose = parseBoolean(paramsMap.getOrDefault(PARAM_VERBOSE, "false"));

		// get and validate base bath
		String basePath = this.parameterMap.get(PARAM_BASE_PATH);
		File basePathF = new File(basePath);
		if (!basePathF.exists() && !basePathF.isDirectory()) {
			String msg = "[{0}] Defined parameter {1} does not point to a valid path at {2}";
			msg = format(msg, PersistenceHandler.class.getName(), PARAM_BASE_PATH, basePathF.getAbsolutePath());
			throw new PrivilegeException(msg);
		}

		File usersPath = getFile(basePath, PARAM_USERS_FILE, PARAM_USERS_FILE_DEF, true);
		File groupsPath = getFile(basePath, PARAM_GROUPS_FILE, PARAM_GROUPS_FILE_DEF, false);
		File rolesPath = getFile(basePath, PARAM_ROLES_FILE, PARAM_ROLES_FILE_DEF, true);
		File tokensPath = getFile(basePath, PARAM_TOKENS_FILE, PARAM_TOKENS_FILE_DEF, false);
		File sessionsPath = getFile(basePath, PARAM_SESSIONS_FILE, PARAM_SESSIONS_FILE_DEF, false);

		// save path to model
		this.usersPath = usersPath;
		this.groupsPath = groupsPath;
		this.rolesPath = rolesPath;
		this.tokensPath = tokensPath;
		this.sessionsPath = sessionsPath;

		this.caseInsensitiveUsername = parseBoolean(
				this.parameterMap.getOrDefault(PARAM_CASE_INSENSITIVE_USERNAME, "true"));
		this.persistSessions = parseBoolean(
				this.parameterMap.getOrDefault(PARAM_PERSIST_SESSIONS, PARAM_PERSIST_SESSIONS_DEF));
		this.externalIdentitiesEnabled = parseBoolean(
				this.parameterMap.getOrDefault(PARAM_EXTERNAL_IDENTITIES_ENABLED, "false"));
		try {
			acquireStoreLocks();
			File externalIdentityLockFile = externalIdentityLockFile();
			if (!this.externalIdentitiesEnabled && externalIdentityLockFile.exists())
				throw new PrivilegeException("This XML store is reserved for external identities; enable "
						+ PARAM_EXTERNAL_IDENTITIES_ENABLED
						+ " to use it");
			if (this.externalIdentitiesEnabled)
				acquireExternalIdentityLock();
			reload();
		} catch (RuntimeException e) {
			close();
			throw e;
		}
	}

	private void acquireStoreLocks() {
		Set<Path> lockPaths = new TreeSet<>((left, right) -> left.toString().compareTo(right.toString()));
		for (File dataFile : List.of(this.usersPath, this.groupsPath, this.rolesPath, this.tokensPath,
				this.sessionsPath)) {
			Path dataPath;
			try {
				dataPath = dataFile.getCanonicalFile().toPath();
			} catch (IOException e) {
				throw new PrivilegeException("Could not acquire the XML persistence store lock", e);
			}
			lockPaths.add(Path.of(dataPath + ".strolch-store.lock"));
		}
		XmlPersistenceSupport.acquireLocks(lockPaths, lockPath -> {
					Files.createDirectories(lockPath.getParent());
					return FileChannel.open(lockPath, StandardOpenOption.CREATE, StandardOpenOption.WRITE);
				}, this.storeLocks::add, "Another process already owns an XML persistence store file",
				"Another handler already owns an XML persistence store file",
				"Could not acquire the XML persistence store lock");
	}

	private void acquireExternalIdentityLock() {
		File lockFile = externalIdentityLockFile();
		XmlPersistenceSupport.acquireLocks(List.of(lockFile.toPath()),
				path -> FileChannel.open(path, StandardOpenOption.CREATE, StandardOpenOption.WRITE), lock -> {
					this.externalIdentityLockChannel = lock.channel();
					this.externalIdentityLock = lock.lock();
				}, "Another process already owns the external identity XML store",
				"Another handler already owns the external identity XML store",
				"Could not acquire the external identity XML store lock");
	}

	private File externalIdentityLockFile() {
		return new File(this.usersPath.getAbsolutePath() + ".external-identities.lock");
	}

	@Override
	public synchronized void close() {
		if (this.closed)
			return;
		this.closed = true;
		try {
			if (this.externalIdentityLock != null)
				this.externalIdentityLock.release();
		} catch (IOException e) {
			logger.warn("Failed to release external identity XML store lock", e);
		} finally {
			this.externalIdentityLock = null;
			try {
				if (this.externalIdentityLockChannel != null)
					this.externalIdentityLockChannel.close();
			} catch (IOException e) {
				logger.warn("Failed to close external identity XML store lock channel", e);
			} finally {
				this.externalIdentityLockChannel = null;
			}
		}
		for (int i = this.storeLocks.size() - 1; i >= 0; i--) {
			XmlPersistenceSupport.StoreLock storeLock = this.storeLocks.get(i);
			try {
				storeLock.lock().release();
			} catch (IOException e) {
				logger.warn("Failed to release XML persistence store lock", e);
			} finally {
				try {
					storeLock.channel().close();
				} catch (IOException e) {
					logger.warn("Failed to close XML persistence store lock channel", e);
				}
			}
		}
		this.storeLocks.clear();
	}

	private File getFile(String basePath, String param, String defaultValue, boolean required) {
		String fileName = this.parameterMap.get(param);
		if (isEmpty(fileName)) {
			fileName = defaultValue;
			if (logger.isDebugEnabled()) {
				String msg = "[{0}] Parameter {1} is not defined, using default {2}!";
				msg = format(msg, PersistenceHandler.class.getName(), param, defaultValue);
				logger.debug(msg);
			}
		}

		File file;
		if (new File(fileName).isAbsolute()) {
			file = new File(fileName);
		} else {
			String path = basePath + "/" + fileName;
			file = new File(path);
		}
		if (required && !file.exists()) {
			String msg = "[{0}] Defined parameter {1} is invalid as file does not exist at path {2}";
			msg = format(msg, PersistenceHandler.class.getName(), param, file.getAbsolutePath());
			throw new PrivilegeException(msg);
		}

		return file;
	}

	/**
	 * Reads the XML configuration files which contain the model. Which configuration files are parsed was defined in
	 * the while calling {@link #initialize(Map)}
	 *
	 * @see #initialize(Map)
	 */
	@Override
	public boolean reload() {
		assertStoreOpen();

		// parse models xml file to XML document
		PrivilegeUsersSaxReader usersXmlHandler = new PrivilegeUsersSaxReader(this.caseInsensitiveUsername,
				this.verbose);
		XmlHelper.parseDocument(this.usersPath, usersXmlHandler, this.verbose);

		PrivilegeGroupsSaxReader groupsXmlHandler = new PrivilegeGroupsSaxReader(this.verbose);
		if (this.groupsPath.exists())
			XmlHelper.parseDocument(this.groupsPath, groupsXmlHandler, this.verbose);

		PrivilegeTokensSaxReader tokensXmlHandler = new PrivilegeTokensSaxReader(this.verbose);
		if (this.tokensPath.exists())
			XmlHelper.parseDocument(this.tokensPath, tokensXmlHandler, this.verbose);

		PrivilegeRolesSaxReader rolesXmlHandler = new PrivilegeRolesSaxReader(this.verbose);
		XmlHelper.parseDocument(this.rolesPath, rolesXmlHandler, this.verbose);

		// ROLES
		synchronized (this.roles) {
			this.roles.clear();
			this.roles.putAll(rolesXmlHandler.getRoles());
		}

		// GROUPS
		synchronized (this.groups) {
			this.groups.clear();
			this.groups.putAll(groupsXmlHandler.getGroups());
		}

		// USERS
		boolean reservationsChanged;
		synchronized (this) {
			Map<String, User> loadedUsersByUsername = new HashMap<>();
			Map<String, User> loadedUsersById = new HashMap<>();
			Map<ExternalIdentityBinding, String> loadedReservations = new HashMap<>();
			Set<ExternalIdentityBinding> activeIdentityBindings = new HashSet<>();
			for (ExternalIdentityReservation reservation : usersXmlHandler.getIdentityReservations()) {
				ExternalIdentityBinding binding = reservation.binding();
				if (loadedReservations.putIfAbsent(binding, reservation.ownerUserId()) != null)
					throw new IllegalStateException("Duplicate external identity reservation");
			}
			usersXmlHandler.getUsersByUsername().forEach((username, user) -> {
				// validate that user does not already exist
				if (loadedUsersByUsername.containsKey(username))
					throw new IllegalStateException(format("The user with username {0} already exists!", username));
				if (loadedUsersById.containsKey(user.getUserId()))
					throw new IllegalStateException(
							format("The user with user ID {0} already exists!", user.getUserId()));
				Set<ExternalIdentityBinding> userBindings = new HashSet<>(user.getLocalIdentityBindings());
				if (user.getExternalIdentity() != null) {
					ExternalIdentity identity = user.getExternalIdentity();
					if (!userBindings.add(new ExternalIdentityBinding(identity.issuer(), identity.subject())))
						throw new IllegalStateException("User contains duplicate external identity bindings");
				}
				if ((!userBindings.isEmpty() || !usersXmlHandler.getIdentityReservations().isEmpty())
						&& !this.externalIdentitiesEnabled)
					throw new PrivilegeException(
							"The store contains external identity bindings but external identity mode is off");
				for (ExternalIdentityBinding binding : userBindings) {
					if (!activeIdentityBindings.add(binding))
						throw new IllegalStateException("Duplicate external identity issuer/subject binding");
					String ownerUserId = loadedReservations.putIfAbsent(binding, user.getUserId());
					if (ownerUserId != null && !ownerUserId.equals(user.getUserId()))
						throw new IllegalStateException("External identity reservation owner conflicts with active binding");
				}
				loadedUsersByUsername.put(username, user);
				loadedUsersById.put(user.getUserId(), user);
			});
			if (!this.externalIdentitiesEnabled && !loadedReservations.isEmpty())
				throw new PrivilegeException(
						"The store contains external identity reservations but external identity mode is off");
			reservationsChanged = loadedReservations.size() != usersXmlHandler.getIdentityReservations().size();
			this.usersByUsername.clear();
			this.usersByUsername.putAll(loadedUsersByUsername);
			this.usersById.clear();
			this.usersById.putAll(loadedUsersById);
			this.identityReservations.clear();
			this.identityReservations.putAll(loadedReservations);
		}

		// TOKENS
		synchronized (this.tokens) {
			this.tokens.clear();
			this.tokens.putAll(tokensXmlHandler.getTokens());
		}

		// SESSIONS
		Map<String, CertificateStub> sessions = new ConcurrentHashMap<>();
		if (this.persistSessions && this.sessionsPath != null && this.sessionsPath.exists()) {
			try {
				CertificateStubsSaxReader reader = new CertificateStubsSaxReader(this.sessionsPath);
				reader.read().forEach(s -> sessions.put(s.getSessionId(), s));
			} catch (Exception e) {
				logger.error("Could not read sessions from file {}", this.sessionsPath, e);
				if (!this.sessionsPath.delete())
					throw new IllegalStateException("Could not delete sessions file " + this.sessionsPath);
			}
		}
		synchronized (this.sessions) {
			this.sessions.clear();
			this.sessions.putAll(sessions);
		}

		this.usersDirty = false;
		this.groupsDirty = false;
		this.rolesDirty = false;
		this.tokensDirty = false;
		this.sessionsDirty = false;
		if (reservationsChanged) {
			this.usersDirty = true;
			writeUsersFile();
		}

		logger.info("Read {} Users, {} Groups, {} Roles, {} Tokens, {} Sessions", this.usersByUsername.size(),
				this.groups.size(), this.roles.size(), this.tokens.size(), this.sessions.size());

		// validate referenced elements exist
		for (User user : this.usersByUsername.values()) {
			ExternalIdentity externalIdentity = user.getExternalIdentity();
			if (externalIdentity != null) {
				if (!this.externalIdentitiesEnabled)
					throw new PrivilegeException(
							"The store contains external identities but external identity mode is off");
				User expectedAccess = ExternalIdentityPersistenceSupport.withEffectiveAccess(user, externalIdentity,
						this.groups, this.groups::get, this.roles, this.roles::containsKey, false);
				if (user.getUserState() != UserState.REMOTE || user.getPasswordCrypt() != null
						|| !expectedAccess.getGroups().equals(user.getGroups())
						|| !expectedAccess.getRoles().equals(user.getRoles()))
					throw new PrivilegeException("External identity user has inconsistent local access data: "
							+ user.getUserId());
			}
			for (String roleName : user.getRoles()) {
				// validate that role exists
				if (getRole(roleName) == null)
					logger.error("Role {} does not exist referenced by user {}", roleName, user.getUsername());
			}

			for (String groupName : user.getGroups()) {
				// validate that group exists
				if (getGroup(groupName) == null)
					logger.error("Group {} does not exist referenced by user {}", groupName, user.getUsername());
			}
		}

		// validate referenced roles exist on groups
		for (Group group : this.groups.values()) {
			for (String roleName : group.roles()) {
				// validate that role exists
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

		return true;
	}

	/**
	 * Writes the model to the XML files. Where the files are written to was defined in the {@link #initialize(Map)}
	 */
	@Override
	public synchronized boolean persist() throws XMLStreamException, IOException {
		assertStoreOpen();
		assertExternalStoreWriteAllowed();
		long start = System.nanoTime();

		boolean saved;
		saved = writeUsersFile();
		saved = writeGroupsFile() || saved;
		saved = writeRolesFile() || saved;
		saved = writeTokensFile() || saved;
		saved = writeSessionsFile() || saved;

		long tookNanos = System.nanoTime() - start;
		if (TimeUnit.NANOSECONDS.toMillis(tookNanos) > 100)
			logger.warn("Persist took {}", formatNanoDuration(tookNanos));
		return saved;
	}

	private void assertExternalStoreWriteAllowed() {
		if (this.usersPath == null || !externalIdentityLockFile().exists())
			return;
		if (!this.externalIdentitiesEnabled
				|| this.externalIdentityLock == null
				|| !this.externalIdentityLock.isValid())
			throw new UnsupportedOperationException(
					"This XML store has external identities and requires its exclusive persistence lock");
	}

	private void writePersistedFile(File targetFile, ThrowingConsumer<File> writer) throws Exception {
		if (!this.externalIdentitiesEnabled) {
			writeAtomically(targetFile, writer);
			return;
		}

		XmlPersistenceSupport.writeDurably(targetFile, writer,
				(parent, path) -> parent.resolve(path.getFileName() + ".tmp"),
				"External identity persistence requires an atomic file move");
	}

	private boolean writeSessionsFile() {
		List<CertificateStub> sessions;
		synchronized (this.sessions) {
			if (!this.persistSessions || !this.sessionsDirty)
				return false;
			sessions = new LinkedList<>(this.sessions.values());
			this.sessionsDirty = false;
		}

		try {
			writePersistedFile(this.sessionsPath, tmpFile -> new CertificateStubsSaxWriter(sessions, tmpFile).write());
			return true;
		} catch (Exception e) {
			synchronized (this.sessions) {
				this.sessionsDirty = true;
			}
			throw new PrivilegeException("Failed to write sessions file", e);
		}
	}

	private boolean writeTokensFile() {
		List<PersonalAccessToken> tokens;
		synchronized (this.tokens) {
			if (!this.tokensDirty)
				return false;
			tokens = new LinkedList<>(this.tokens.values());
			this.tokensDirty = false;
		}

		try {
			writePersistedFile(this.tokensPath, tmpFile -> new PrivilegeTokensSaxWriter(tokens, tmpFile).write());
			return true;
		} catch (Exception e) {
			synchronized (this.tokens) {
				this.tokensDirty = true;
			}
			throw new PrivilegeException("Failed to write tokens file", e);
		}
	}

	private boolean writeRolesFile() {
		List<Role> roles;
		synchronized (this.roles) {
			if (!this.rolesDirty)
				return false;
			roles = new LinkedList<>(this.roles.values());
			this.rolesDirty = false;
		}

		try {
			writePersistedFile(this.rolesPath, tmpFile -> new PrivilegeRolesSaxWriter(roles, tmpFile).write());
			return true;
		} catch (Exception e) {
			synchronized (this.roles) {
				this.rolesDirty = true;
			}
			throw new PrivilegeException("Failed to write roles file", e);
		}
	}

	private boolean writeGroupsFile() {
		List<Group> groups;
		synchronized (this.groups) {
			if (!this.groupsDirty)
				return false;
			groups = new LinkedList<>(this.groups.values());
			this.groupsDirty = false;
		}

		try {
			writePersistedFile(this.groupsPath, tmpFile -> new PrivilegeGroupsSaxWriter(groups, tmpFile).write());
			return true;
		} catch (Exception e) {
			synchronized (this.groups) {
				this.groupsDirty = true;
			}
			throw new PrivilegeException("Failed to write groups file", e);
		}
	}

	private boolean writeUsersFile() {
		List<User> users;
		List<ExternalIdentityReservation> identityReservations;
		synchronized (this) {
			if (!this.usersDirty)
				return false;
			users = getAllUsers();
			identityReservations = this.identityReservations.entrySet().stream()
					.map(entry -> new ExternalIdentityReservation(entry.getKey(), entry.getValue())).toList();
			this.usersDirty = false;
		}

		try {
			writePersistedFile(this.usersPath,
					tmpFile -> new PrivilegeUsersSaxWriter(users, identityReservations, tmpFile).write());
			return true;
		} catch (Exception e) {
			synchronized (this) {
				this.usersDirty = true;
			}
			if (this.externalIdentitiesEnabled)
				this.externalIdentityStorageFailed = true;
			throw new PrivilegeException("Failed to write users file", e);
		}
	}

	protected String evaluateUsername(String username) {
		return this.caseInsensitiveUsername ? username.toLowerCase() : username;
	}
}
