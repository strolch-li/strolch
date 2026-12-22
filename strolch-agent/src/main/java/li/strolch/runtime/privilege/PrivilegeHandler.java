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
package li.strolch.runtime.privilege;

import li.strolch.privilege.base.PrivilegeException;
import li.strolch.privilege.handler.SystemAction;
import li.strolch.privilege.handler.SystemActionWithResult;
import li.strolch.privilege.model.Certificate;
import li.strolch.privilege.model.PrivilegeContext;
import li.strolch.privilege.model.Usage;
import li.strolch.privilege.model.internal.ExternalIdentityBinding;
import li.strolch.runtime.StrolchConstants;

import java.util.List;

/**
 * The privilege handler for authenticating users and performing actions as a system user
 *
 * @author Robert von Burg <eitch@eitchnet.ch>
 */
public interface PrivilegeHandler {

	/**
	 * Reloads the configuration, by re-initializing the underlying privilege handler
	 */
	void reloadConfiguration();

	/**
	 * Authenticate a user
	 *
	 * @param username the username
	 * @param password the password
	 *
	 * @return the certificate
	 *
	 * @see li.strolch.privilege.handler.PrivilegeHandler#authenticate(String, char[], boolean)
	 */
	Certificate authenticate(String username, char[] password);

	/**
	 * Authenticate a user
	 *
	 * @param username  the username
	 * @param password  the password
	 * @param source    the source of the request
	 * @param usage     the usage for this authentication
	 * @param keepAlive should this session be kept alive
	 *
	 * @return the certificate
	 *
	 * @see li.strolch.privilege.handler.PrivilegeHandler#authenticate(String, char[], boolean)
	 */
	Certificate authenticate(String username, char[] password, String source, Usage usage, boolean keepAlive);

	/**
	 * Authenticates a user using a Personal Access Token (PAT)
	 *
	 * @param token  the raw personal access token in the format {@code tokenId:tokenValue}
	 * @param source the source of the request
	 *
	 * @return the {@link Certificate} for the authenticated user
	 *
	 * @see li.strolch.privilege.handler.PrivilegeHandler#authenticatePersonalAccessToken(String, String)
	 */
	Certificate authenticatePersonalAccessToken(String token, String source);

	/**
	 * Authenticates a user on a remote Single Sign On service. This is implemented by the
	 *
	 * @param data the data to perform the SSO
	 *
	 * @return the {@link Certificate} for the user
	 *
	 * @throws PrivilegeException if something goes wrong with the SSO
	 */
	Certificate authenticateSingleSignOn(Object data) throws PrivilegeException;

	/**
	 * Authenticates a user on a remote Single Sign On service. This is implemented by the
	 *
	 * @param data   the data to perform the SSO
	 * @param source the source of the request
	 *
	 * @return the {@link Certificate} for the user
	 *
	 * @throws PrivilegeException if something goes wrong with the SSO
	 */
	Certificate authenticateSingleSignOn(Object data, String source) throws PrivilegeException;

	/**
	 * Issues a session for a registered, verified external identity using the identity's block state, its manual role
	 * override or otherwise the given application-mapped roles
	 *
	 * @param userId      the immutable Strolch user ID of the external identity
	 * @param mappedRoles the roles derived by the application from verified provider attributes
	 * @param source      the source of the request
	 *
	 * @return the {@link Certificate} for the user
	 *
	 * @throws PrivilegeException if the identity is pending, blocked or unknown
	 */
	default Certificate authenticateExternalIdentity(String userId, java.util.Set<String> mappedRoles, String source)
			throws PrivilegeException {
		throw new UnsupportedOperationException("External identity authentication is not supported");
	}

	default Certificate authenticateLinkedIdentity(ExternalIdentityBinding binding, String source)
			throws PrivilegeException {
		throw new UnsupportedOperationException("Linked external identity authentication is not supported");
	}

	default void reauthenticateLocalAccount(Certificate certificate, char[] password) throws PrivilegeException {
		throw new UnsupportedOperationException("Local account reauthentication is not supported");
	}

	default List<ExternalIdentityBinding> getLocalIdentityBindings(Certificate certificate) throws PrivilegeException {
		throw new UnsupportedOperationException("Local external identity linking is not supported");
	}

	default void linkLocalIdentity(Certificate certificate, ExternalIdentityBinding binding) throws PrivilegeException {
		throw new UnsupportedOperationException("Local external identity linking is not supported");
	}

	default void unlinkLocalIdentity(Certificate certificate, ExternalIdentityBinding binding, char[] password)
			throws PrivilegeException {
		throw new UnsupportedOperationException("Local external identity unlinking is not supported");
	}

	default String releaseLocalIdentityReservation(Certificate certificate, ExternalIdentityBinding binding)
			throws PrivilegeException {
		throw new UnsupportedOperationException("External identity reservation recovery is not supported");
	}

	/**
	 * Performs a refresh of the given certificate's session by returning a new certificate
	 *
	 * @param certificate the certificate to refresh
	 * @param source      the source of the request
	 *
	 * @return certificate a new certificate
	 */
	Certificate refreshSession(Certificate certificate, String source);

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
	 * Returns the {@link PrivilegeContext} for the given certificate
	 *
	 * @param certificate the certificate
	 *
	 * @return the {@link PrivilegeContext} for the given certificate
	 *
	 * @throws PrivilegeException if the certificate is not valid anymore
	 * @see li.strolch.privilege.handler.PrivilegeHandler#validate(li.strolch.privilege.model.Certificate)
	 */
	PrivilegeContext validate(Certificate certificate) throws PrivilegeException;

	/**
	 * Returns the {@link PrivilegeContext} for the given certificate
	 *
	 * @param certificate the certificate
	 * @param source      the source of the request
	 *
	 * @return the {@link PrivilegeContext} for the given certificate
	 *
	 * @throws PrivilegeException if the certificate is not valid anymore
	 * @see li.strolch.privilege.handler.PrivilegeHandler#validate(li.strolch.privilege.model.Certificate)
	 */
	PrivilegeContext validate(Certificate certificate, String source) throws PrivilegeException;

	/**
	 * Returns the {@link PrivilegeContext} for the given authentication token
	 *
	 * @param authToken the authentication token
	 *
	 * @return the {@link PrivilegeContext} for the given token
	 *
	 * @throws PrivilegeException if the token is not valid anymore
	 * @see li.strolch.privilege.handler.PrivilegeHandler#validate(String)
	 */
	PrivilegeContext validate(String authToken) throws PrivilegeException;

	/**
	 * Returns the {@link PrivilegeContext} for the given authentication token
	 *
	 * @param authToken the authentication token
	 * @param source    the source of the request
	 *
	 * @return the {@link PrivilegeContext} for the given token
	 *
	 * @throws PrivilegeException if the token is not valid anymore
	 * @see li.strolch.privilege.handler.PrivilegeHandler#validate(String, String)
	 */
	PrivilegeContext validate(String authToken, String source) throws PrivilegeException;

	/**
	 * Validates that the given {@link PrivilegeContext} is still valid
	 *
	 * @param ctx the {@link PrivilegeContext} to validate
	 *
	 * @throws PrivilegeException
	 */
	void validateSystemSession(PrivilegeContext ctx) throws PrivilegeException;

	/**
	 * Invalidates the given certificate
	 *
	 * @param certificate the certificate
	 *
	 * @return true if the certificate was invalidated, or false if it was already invalidated
	 *
	 * @see li.strolch.privilege.handler.PrivilegeHandler#invalidate(li.strolch.privilege.model.Certificate)
	 */
	boolean invalidate(Certificate certificate);

	/**
	 * Notifies that the session has timed out, i.e. the certificate must be invalidated
	 *
	 * @param certificate the certificate that has timed out
	 *
	 * @return true if the certificate was invalidated, or false it was already invalidated
	 *
	 * @see li.strolch.privilege.handler.PrivilegeHandler#invalidate(li.strolch.privilege.model.Certificate)
	 */
	boolean sessionTimeout(Certificate certificate);

	/**
	 * Run the given {@link SystemAction} as the given system user
	 *
	 * @param username the system username
	 * @param action   the action to perform
	 *
	 * @throws PrivilegeException if there is something wrong
	 * @throws Exception          if anything else goes wrong during execution
	 */
	void runAs(String username, SystemAction action) throws PrivilegeException, Exception;

	/**
	 * Run the given {@link SystemActionWithResult} as the given system user
	 *
	 * @param username the system username
	 * @param action   the action to perform
	 *
	 * @return the result
	 *
	 * @throws PrivilegeException if there is something wrong
	 * @throws Exception          if anything else goes wrong during execution
	 */
	<T> T runWithResult(String username, SystemActionWithResult<T> action) throws PrivilegeException, Exception;

	/**
	 * Run the given {@link PrivilegedRunnable} as the given system user
	 *
	 * @param username the system username
	 * @param runnable the runnable to perform
	 *
	 * @throws PrivilegeException if there is something wrong
	 * @throws Exception          if anything else goes wrong during execution
	 */
	void runAs(String username, PrivilegedRunnable runnable) throws PrivilegeException, Exception;

	/**
	 * Run the given {@link PrivilegedRunnable} as the given system user
	 *
	 * @param username the system username
	 * @param runnable the runnable to perform
	 *
	 * @return the result
	 *
	 * @throws PrivilegeException if there is something wrong
	 * @throws Exception          if anything else goes wrong during execution
	 */
	<T> T runWithResult(String username, PrivilegedRunnableWithResult<T> runnable) throws PrivilegeException, Exception;

	/**
	 * Run the given {@link SystemAction} as the system user {@link StrolchConstants#SYSTEM_USER_AGENT}
	 *
	 * @param action the action to perform
	 *
	 * @throws PrivilegeException if there is something wrong
	 * @throws Exception          if anything else goes wrong during execution
	 */
	void runAsAgent(SystemAction action) throws PrivilegeException, Exception;

	/**
	 * Run the given {@link SystemActionWithResult} as the system user {@link StrolchConstants#SYSTEM_USER_AGENT}
	 *
	 * @param action the action to perform
	 *
	 * @throws PrivilegeException if there is something wrong
	 * @throws Exception          if anything else goes wrong during execution
	 */
	<T> T runAsAgentWithResult(SystemActionWithResult<T> action) throws PrivilegeException, Exception;

	/**
	 * Run the given {@link PrivilegedRunnable} as the system user {@link StrolchConstants#SYSTEM_USER_AGENT}
	 *
	 * @param runnable the runnable to perform
	 *
	 * @throws PrivilegeException if there is something wrong
	 * @throws Exception          if anything else goes wrong during execution
	 */
	void runAsAgent(PrivilegedRunnable runnable) throws PrivilegeException, Exception;

	/**
	 * Run the given {@link PrivilegedRunnableWithResult} as the system user {@link StrolchConstants#SYSTEM_USER_AGENT}
	 *
	 * @param runnable the runnable to perform
	 *
	 * @return the result
	 *
	 * @throws PrivilegeException if there is something wrong
	 * @throws Exception          if anything else goes wrong during execution
	 */
	<T> T runAsAgentWithResult(PrivilegedRunnableWithResult<T> runnable) throws PrivilegeException, Exception;

	/**
	 * Run the given {@link PrivilegedRunnableWithResult} as the given system user
	 *
	 * @param username the system username
	 * @param runnable the runnable to perform
	 *
	 * @return the result
	 *
	 * @throws PrivilegeException if there is something wrong
	 * @throws Exception          if anything else goes wrong during execution
	 */
	<T> T runAsWithResult(String username, PrivilegedRunnableWithResult<T> runnable)
			throws PrivilegeException, Exception;

	/**
	 * Opens a {@link PrivilegeContext} as the system user {@link StrolchConstants#SYSTEM_USER_AGENT}
	 *
	 * @throws PrivilegeException if there is something wrong
	 */
	PrivilegeContext openAgentSystemUserContext() throws PrivilegeException;

	/**
	 * Returns the {@link li.strolch.privilege.handler.PrivilegeHandler}
	 *
	 * @return the {@link li.strolch.privilege.handler.PrivilegeHandler}
	 */
	li.strolch.privilege.handler.PrivilegeHandler getPrivilegeHandler();
}