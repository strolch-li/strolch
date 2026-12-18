# External identity persistence

`XmlPersistenceHandler` stores verified external identity bindings and their local access controls in the users XML
file. `PerElementXmlPersistenceHandler` stores them with the user model and authorization state in the per-element
store. Enable external-identity persistence only when the chosen XML store can meet the following operational
requirements.

## Enabling the mode

Set the persistence-handler parameter `externalIdentitiesEnabled=true` on either `XmlPersistenceHandler` or
`PerElementXmlPersistenceHandler`. Other persistence handlers reject external-identity operations. The first start in
this mode creates a persistent `<users file>.external-identities.lock` marker; afterwards, a handler without the
parameter refuses to load the store. Per-element mode also creates `.per-element.strolch-store.lock`. Older Strolch
versions do not understand external identities, so back up the store before enabling the mode and use that backup for
any downgrade.

When `autoMigrateMonolithic=true`, per-element mode copies every existing monolithic source file to a unique
`monolithic-backups/migration-*` directory under the store base path before conversion. `manifest.properties` records
the original paths and SHA-256 hashes; `.per-element-migration.properties` journals the conversion. The handler only
marks migration complete and removes a source file after the per-element model reloads successfully and the source
still matches its backup. A failed or interrupted migration keeps the archive and source files; startup fails closed if
the sources have changed, the archive cannot be verified, or different source IDs map to the same sanitized filename.
Disabling automatic migration does not permit loading a partial conversion. Keep the archive until a current
per-element backup is verified. Restoring the migration archive returns to the pre-conversion point and discards later
changes; a backup containing external identities still requires a framework version that understands them.

## Identity binding and access controls

`PrivilegeHandler.registerExternalIdentity` atomically creates or resolves a `REMOTE` user bound to the exact verified
`(issuer, subject)` pair. The binding is immutable and unique; registration never links to, renames, or replaces an
existing local, system, disabled, or differently bound user, and case-variant username collisions are rejected under
the same lock as local user creation. Usernames and email addresses are not identity proof.

Each `ExternalIdentity` stores a block flag, a nullable manual role override, and the most recent application-mapped
roles. Effective roles are computed as: blocked → none; override present → exactly that set, including an empty set;
otherwise → the mapped roles supplied by the application at the latest `authenticateExternalIdentity` call. Every
effective role must exist. Identities without effective roles raise `ExternalIdentityPendingException` and receive no
certificate. Strolch does not map provider claims to roles; that policy belongs to the application.

`getExternalIdentities(Certificate)`, `getExternalIdentity(Certificate, userId)` and
`updateExternalIdentity(Certificate, userId, identity)` apply the normal `PrivilegeGetUser`/`PrivilegeModifyUser`
policies. Updates may change only the block flag and override; mapped roles and the binding are preserved.

## Session binding and revocation

Certificates and persisted sessions carry the stable user ID and the user's authorization version. Any change of an
external identity's effective roles, block flag or override increments the version, invalidates live sessions, and
makes persisted sessions with an older version unrestorable. On load, sessions with a legacy session ID format, without
a user ID or authorization version, or with a mismatching user are discarded, so upgrading signs users out once. This
binding applies to all users, not only external identities.

## Single-writer boundary

Both XML handlers acquire operating-system file locks for their configured monolithic data-file paths.
`PerElementXmlPersistenceHandler` also acquires a store-wide lock for its base path, plus the external-identity marker
lock when external identities are enabled.
Locks are held until `PersistenceHandler.close()` or `PrivilegeHandler.stop()` completes. A second lock-aware handler
fails initialization rather than loading a potentially stale copy. Lock files are persistent coordination files and
must not be deleted while a handler is running.

Per-element reload is serialized with model reads and mutations. A fresh store and a first monolithic migration create
the required model directories. Once the per-element store lock, migration state, or model/state directories establish
an existing store, every required model directory must already be present and listable; startup or reload fails instead
of recreating or treating an unavailable directory as empty. A failed reload does not publish a partial snapshot, so the
previous in-memory model remains active.

These locks coordinate only Strolch versions that implement this protocol. Before upgrading a store or enabling
external identities, stop all older Strolch processes, other applications, editors, and scripts that can write the XML
files. Older binaries do not honor the new data-file locks, so concurrent use with them is unsupported. The XML store is
not supported as a multi-host shared filesystem. Use one active writer on a local filesystem with reliable advisory
file locks; do not rely on network-filesystem lock semantics.

## Atomicity and durability

When external-identity mode is enabled, each model or authorization-state replacement is written to a sibling temporary
file, the file contents are synchronized, the replacement must use an atomic move, and the containing directory is
synchronized. If an atomic move or sync operation is unavailable or fails, persistence fails closed; it does not fall
back to a non-atomic write. The target directory must therefore support same-directory atomic replacement and the
required file and directory sync operations.

If an external-identity write or sync fails, the running per-element handler rejects subsequent user lookups. In
monolithic `XmlPersistenceHandler` mode, a failed durable write of the users file marks the store unavailable and
subsequent model, identity and session lookups fail until restart. Stop the application and reconcile the on-disk state
and intended authorization change before restarting: even when replacement failed, a sync failure can leave the outcome
uncertain. Do not assume the failed change was committed.

This is per-file atomicity, not a transaction across all configured XML files. Identity bindings, blocks, manual role
overrides, and authorization versions are stored together in the users file. Persisted sessions are separately
version-bound to their stable user ID; after an authorization update, a session with an old version is rejected on
restart even if a crash occurs before the session file is rewritten.

`PrivilegeHandler.stop()` cancels deferred session writes and releases the backend lock. Explicitly persist any other
pending changes before stopping; external-identity authorization updates and session revocations are synchronously
committed by their update path. Direct users of either XML handler must call `close()` when finished. Do not copy,
replace, or edit the store files while a handler is active.