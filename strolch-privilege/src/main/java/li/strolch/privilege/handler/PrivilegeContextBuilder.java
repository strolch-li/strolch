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
import li.strolch.privilege.base.PrivilegeConflictResolution;
import li.strolch.privilege.base.PrivilegeException;
import li.strolch.privilege.base.PrivilegeModelException;
import li.strolch.privilege.helper.ModelHelper;
import li.strolch.privilege.model.*;
import li.strolch.privilege.model.internal.PasswordCrypt;
import li.strolch.privilege.model.internal.PersonalAccessToken;
import li.strolch.privilege.model.internal.Role;
import li.strolch.privilege.model.internal.User;
import li.strolch.privilege.policy.PrivilegePolicy;
import li.strolch.utils.dbc.DBC;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.time.ZonedDateTime;
import java.util.*;

import static java.text.MessageFormat.format;
import static java.util.stream.Collectors.toCollection;
import static java.util.stream.Collectors.toSet;
import static java.util.stream.Stream.concat;
import static li.strolch.privilege.base.PrivilegeConstants.*;
import static li.strolch.privilege.helper.ModelHelper.streamAllRolesForGroups;

public class PrivilegeContextBuilder {
	protected static final Logger logger = LoggerFactory.getLogger(PrivilegeContextBuilder.class);

	protected final Map<String, Class<PrivilegePolicy>> policyMap;
	protected final DefaultPrivilegeHandler privilegeHandler;
	protected final EncryptionHandler encryptionHandler;
	protected final PrivilegeConflictResolution conflictResolution;
	protected final PersistenceHandler persistenceHandler;
	protected final boolean allowSessionRefresh;

	protected Set<String> groups;
	protected Set<String> rolesWithGroupRoles;
	protected Map<String, String> properties;

	public PrivilegeContextBuilder(DefaultPrivilegeHandler privilegeHandler) {
		this.privilegeHandler = privilegeHandler;
		this.allowSessionRefresh = this.privilegeHandler.allowSessionRefresh;
		this.encryptionHandler = this.privilegeHandler.getEncryptionHandler();
		this.persistenceHandler = privilegeHandler.persistenceHandler;
		this.policyMap = privilegeHandler.policyMap;
		this.conflictResolution = privilegeHandler.privilegeConflictResolution;
	}

	public PrivilegeContext buildPrivilegeContext(Usage usage, User user, String source, ZonedDateTime loginTime,
			boolean keepAlive) {
		String tokenValue = this.encryptionHandler.nextToken();
		String sessionId = SESSION_ID_PREFIX + UUID.randomUUID();
		PasswordCrypt authTokenCrypt = this.encryptionHandler.hashPassword(tokenValue.toCharArray(),
				this.encryptionHandler.nextSalt());
		String authToken = sessionId + ":" + tokenValue;
		return buildPrivilegeContext(usage, user, authTokenCrypt, authToken, sessionId, source, loginTime, keepAlive);
	}

	public PrivilegeContext buildPrivilegeContext(PersonalAccessToken personalAccessToken, User user, String source,
			ZonedDateTime loginTime) {
		DBC.PRE.assertNotEmpty("source must not be empty!", source);

		prepare(user);

		Map<String, Privilege> privileges = new HashMap<>();
		Map<String, PrivilegePolicy> policies = new HashMap<>();

		// cache the privileges and policies for this user by the privileges defined on the token
		for (Privilege privilege : personalAccessToken.privileges().values()) {
			String privilegeName = privilege.name();
			privileges.put(privilegeName, privilege);

			// cache the policy for the privilege
			addPolicyForPrivilege(policies, privilege, privilegeName);
		}

		String tokenValue = this.encryptionHandler.nextToken();
		String sessionId = SESSION_ID_PREFIX + UUID.randomUUID();
		PasswordCrypt authTokenCrypt = this.encryptionHandler.hashPassword(tokenValue.toCharArray(),
				this.encryptionHandler.nextSalt());
		String authToken = sessionId + ":" + tokenValue;

		return createContext(Usage.API, user, authTokenCrypt, authToken, sessionId, source, loginTime, false,
				privileges, policies);
	}

	public PrivilegeContext buildPrivilegeContext(Usage usage, User user, PasswordCrypt authTokenCrypt,
			String sessionId, String source, ZonedDateTime loginTime, boolean keepAlive) {
		return buildPrivilegeContext(usage, user, authTokenCrypt, null, sessionId, source, loginTime, keepAlive);
	}

	public PrivilegeContext buildPrivilegeContext(Usage usage, User user, PasswordCrypt authTokenCrypt,
			String authToken, String sessionId, String source, ZonedDateTime loginTime, boolean keepAlive) {
		DBC.PRE.assertNotEmpty("source must not be empty!", source);

		keepAlive = keepAlive && allowSessionRefresh;

		prepare(user);

		Map<String, Privilege> privileges = new HashMap<>();
		Map<String, PrivilegePolicy> policies = new HashMap<>();

		// cache the privileges and policies for this user by role
		addPrivilegesForRoles(this.rolesWithGroupRoles, user.getUsername(), privileges, policies);

		return createContext(usage, user, authTokenCrypt, authToken, sessionId, source, loginTime, keepAlive,
				privileges, policies);
	}

	private PrivilegeContext createContext(Usage usage, User user, PasswordCrypt authTokenCrypt, String authToken,
			String sessionId, String source, ZonedDateTime loginTime, boolean keepAlive,
			Map<String, Privilege> privileges, Map<String, PrivilegePolicy> policies) {

		Certificate certificate = new Certificate(usage, sessionId, user.getUserId(), user.getUsername(),
				user.getFirstname(), user.getLastname(), user.getUserState(), authTokenCrypt, authToken, source,
				loginTime, keepAlive, user.getLocale(), this.groups, this.rolesWithGroupRoles, this.properties,
				user.getAuthorizationVersion());

		if (this.privilegeHandler.verbose)
			logger.info("Created PrivilegeContext for user {} with groups {} with roles {} with properties {}",
					user.getUsername(), this.groups, this.rolesWithGroupRoles, this.properties);
		return new PrivilegeContext(certificate, privileges, policies);
	}

	public UserPrivileges buildUserPrivilege(User user) {
		prepare(user);

		// cache the privileges and policies for this user by role
		Map<String, Privilege> privileges = new HashMap<>();
		addPrivilegesForRoles(this.rolesWithGroupRoles, user.getUsername(), privileges, new HashMap<>());

		return new UserPrivileges(user.asUserRep(), this.groups, this.rolesWithGroupRoles,
				Set.copyOf(privileges.values()));
	}

	public GroupPrivileges buildGroupPrivilege(Group group) {
		Set<String> groupRoles = group.roles().stream().sorted().collect(toCollection(TreeSet::new));

		// cache the privileges and policies for this group by role
		Map<String, Privilege> privileges = new HashMap<>();
		addPrivilegesForRoles(groupRoles, group.name(), privileges, new HashMap<>());

		return new GroupPrivileges(group, privileges.keySet());
	}

	protected void prepare(User user) {
		Set<Group> groups = user
				.getGroups()
				.stream()
				.sorted()
				.map(this::getGroup)
				.filter(Objects::nonNull)
				.filter(ModelHelper::isGroupActive)
				.collect(toCollection(TreeSet::new));

		this.groups = groups.stream().map(Group::name).collect(toCollection(TreeSet::new));
		Set<String> userDirectRoles = user.getRoles().stream().sorted().collect(toCollection(TreeSet::new));
		if (this.groups.isEmpty() && userDirectRoles.isEmpty())
			throw new AccessDeniedException("User " + user.getUsername() + " has no active groups or roles!");

		this.rolesWithGroupRoles = concat(user.getRoles().stream(), streamAllRolesForGroups(groups.stream()))
				.sorted()
				.collect(toCollection(TreeSet::new));
		if (this.rolesWithGroupRoles.isEmpty())
			throw new AccessDeniedException("No roles were evaluated for user " + user.getUsername());

		this.properties = new HashMap<>(user.getProperties());

		// copy properties from groups to user properties
		copyGroupProperties(user, groups);
	}

	protected Group getGroup(String groupName) {
		Group group = this.persistenceHandler.getGroup(groupName);
		if (group != null)
			return group;
		logger.error("Group {} does not exist!", groupName);
		return null;
	}

	protected void copyGroupProperties(User user, Set<Group> groups) {
		for (Group group : groups) {
			Map<String, String> groupProperties = group.getProperties();
			for (Map.Entry<String, String> entry : groupProperties.entrySet()) {
				String key = entry.getKey();

				// we have special handling for certain duplicate group properties
				if (this.properties.containsKey(key) && handleDuplicateGroupProperty(key, group))
					continue;

				String value = entry.getValue();
				String replaced = this.properties.put(key, value);
				if (replaced != null && !replaced.equals(value)) {
					logger.error("Duplicate property {} for user {} from group {} replaced: {} with: {}", key,
							user.getUsername(), group.name(), replaced, value);
				}
			}
		}
	}

	protected boolean handleDuplicateGroupProperty(String key, Group group) {
		return switch (key) {
			case LOCATION, ORGANISATION -> mergePropertyCommaSeparated(key, group);
			case PRIMARY_LOCATION -> removeProperty(key);
			default -> false;
		};
	}

	protected boolean removeProperty(String key) {
		this.properties.remove(key);
		return true;
	}

	protected boolean mergePropertyCommaSeparated(String key, Group group) {
		String currentValue = this.properties.get(key);
		String groupValue = group.getProperty(key);

		Set<String> values = Arrays.stream(currentValue.split(",")).map(String::trim).collect(toSet());
		if (!values.contains(groupValue))
			this.properties.put(key, currentValue + "," + groupValue);

		return true;
	}

	protected void addPrivilegesForRoles(Set<String> roles, String name, Map<String, Privilege> privileges,
			Map<String, PrivilegePolicy> policies) {

		for (String roleName : roles) {
			Role role = this.persistenceHandler.getRole(roleName);
			if (role == null) {
				logger.error("Role {} does not exist for user/group {}", roleName, name);
			} else {
				addPrivilegesForRole(name, role, privileges, policies);
			}
		}
	}

	protected void addPrivilegesForRole(String name, Role role, Map<String, Privilege> privileges,
			Map<String, PrivilegePolicy> policies) {

		for (Privilege privilege : role.privilegeMap().values()) {
			String privilegeName = privilege.name();

			if (!privileges.containsKey(privilegeName)) {
				privileges.put(privilegeName, privilege);
			} else {
				handleDuplicatePrivilege(name, role, privileges, privilege, privilegeName);
			}

			// cache the policy for the privilege
			addPolicyForPrivilege(policies, privilege, privilegeName);
		}
	}

	protected void addPolicyForPrivilege(Map<String, PrivilegePolicy> policies, Privilege privilege,
			String privilegeName) {
		String policyName = privilege.getPolicy();
		if (policies.containsKey(policyName))
			return;

		PrivilegePolicy policy = getPolicy(policyName);
		if (policy == null) {
			logger.error("The Policy {} does not exist for Privilege {}", policyName, privilegeName);
		} else {
			policies.put(policyName, policy);
		}
	}

	protected void handleDuplicatePrivilege(String name, Role role, Map<String, Privilege> privileges,
			Privilege additionalPrivilege, String privilegeName) {

		// for strict, we have to throw an exception
		if (this.conflictResolution.isStrict())
			throw new PrivilegeModelException(
					format("User/Group {0} has conflicts for privilege {1} with role {2}", name, privilegeName,
							role.name()));

		// merge privileges
		Privilege knownPrivilege = privileges.get(privilegeName);
		boolean allAllowed = knownPrivilege.isAllAllowed() || additionalPrivilege.isAllAllowed();
		Set<String> allowList;
		Set<String> denyList;
		if (allAllowed) {
			allowList = Set.of();
			denyList = Set.of();
		} else {
			allowList = new HashSet<>(knownPrivilege.getAllowList());
			allowList.addAll(additionalPrivilege.getAllowList());
			denyList = new HashSet<>(knownPrivilege.getDenyList());
			denyList.addAll(additionalPrivilege.getDenyList());
		}

		String policy = knownPrivilege.getPolicy();
		privileges.put(privilegeName, new Privilege(knownPrivilege.getName(), policy, allAllowed, denyList, allowList));
	}

	/**
	 * <p>
	 * This method instantiates a {@link PrivilegePolicy} object from the given policyName. The {@link PrivilegePolicy}
	 * is not stored in a database. The privilege name is a class name and is then used to instantiate a new
	 * {@link PrivilegePolicy} object
	 * </p>
	 *
	 * @param policyName the class name of the {@link PrivilegePolicy} object to return
	 *
	 * @return the {@link PrivilegePolicy} object
	 *
	 * @throws PrivilegeException if the {@link PrivilegePolicy} object for the given policy name could not be
	 *                            instantiated
	 */
	protected PrivilegePolicy getPolicy(String policyName) {

		// get the policies class
		Class<PrivilegePolicy> policyClazz = this.policyMap.get(policyName);
		if (policyClazz == null)
			return null;

		// instantiate the policy
		PrivilegePolicy policy;
		try {
			policy = policyClazz.getConstructor().newInstance();
		} catch (Exception e) {
			String msg = "The class for the policy with the name {0} does not exist!{1}";
			msg = format(msg, policyName, policyName);
			throw new PrivilegeModelException(msg, e);
		}

		policy.initialize(this.privilegeHandler);
		return policy;
	}
}
