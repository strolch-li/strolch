# strolch-privilege

Role-Based Access Control (RBAC) Implementation for Strolch.

## Overview
The `strolch-privilege` module is a lightweight and extensible library for securing access to resources and actions within the Strolch framework. It provides a robust API for authentication, authorization, session management, and multi-factor authentication.

## Features
- **RBAC**: Flexible Role-Based Access Control with support for Users, Roles, and Groups.
- **Extensible Policies**: Custom logic for privilege validation via `PrivilegePolicy`.
- **Multi-Factor Authentication**: Support for challenge-response mechanisms (e.g., email-based MFA).
- **Password Strength Validation**: Configurable rules for password complexity.
- **Personal Access Tokens (PATs)**: Secure programmatic access with restricted scopes.
- **SSO Integration**: Pluggable Single Sign-On handlers.
- **LDAP Support**: Authenticate users and map groups from an LDAP directory.
- **Persistence**: File-based (XML) or custom persistence for security data.
- **Session Persistence**: Optional persistence of active user sessions across application restarts.

## Documentation
- [Technical Specification](docs/technical-spec.md) - Detailed architecture and configuration guide.
- [Personal Access Tokens](docs/PersonalAccessToken.md) - Guide for using and managing PATs.
- [Per-Element XML Persistence](docs/PerElementXmlPersistenceHandler.md) - Specification for granular, per-element XML and state persistence.

## Setup

### 1. Strolch Configuration
Configure the `PrivilegeHandler` and its sub-components in your `StrolchConfiguration.xml`:

```xml
<Component>
    <name>PrivilegeHandler</name>
    <api>li.strolch.privilege.handler.PrivilegeHandler</api>
    <impl>li.strolch.privilege.handler.DefaultPrivilegeHandler</impl>
    <Properties>
        <persistSessions>true</persistSessions>
        <persistSessionsPath>data/sessions.dat</persistSessionsPath>
    </Properties>
</Component>
```

### 2. Encryption and Persistence
You must also configure handlers for encryption and persistence:

```xml
<Component>
    <name>EncryptionHandler</name>
    <api>li.strolch.privilege.handler.EncryptionHandler</api>
    <impl>li.strolch.privilege.handler.DefaultEncryptionHandler</impl>
</Component>

<Component>
    <name>PersistenceHandler</name>
    <api>li.strolch.privilege.handler.PersistenceHandler</api>
    <impl>li.strolch.privilege.handler.XmlPersistenceHandler</impl>
    <Properties>
        <basePath>config</basePath>
    </Properties>
</Component>
```

## External Identity Group Mapping

Applications that authenticate external identities can use `RemoteGroupMappingModel` to translate verified provider
groups into Strolch groups and roles. A group-mapping file may contain only explicit group mappings; `groupConfigs` is
optional:

```json
{
  "groupMappings": {
    "intruvia-admins": "Admins",
    "intruvia-viewer": "Viewers"
  }
}
```

The target groups must exist in the Strolch privilege model, and their configured roles determine access. When no
explicit mapping exists for a remote group, a local group with the same name is also matched. Treat verified provider
group claims as authorization data: same-name matching can grant access to any local group whose name appears in those
claims. An explicit mapping replaces that remote group's same-name lookup.

`groupConfigs` may additionally assign `roles` or `groups` directly to a remote group; these assignments are additive to
group membership resolved through `groupMappings` or same-name matching. For example, a role-only configuration can
omit `groupMappings`:

```json
{
  "groupConfigs": {
    "intruvia-viewer": {
      "roles": ["Viewer"]
    }
  }
}
```

After mapping verified claims, pass both returned sets to the group-aware
`PrivilegeHandler.authenticateExternalIdentity(userId, mappedGroups, mappedRoles, source, keepAlive)` overload. The
groups and roles are persisted separately from the effective user access, validated against the privilege model, and
applied atomically. Changes to effective access invalidate existing sessions. A blocked identity has no access; a
manual role override replaces both mapped groups and mapped roles, including when the override is empty. The older
role-only overload remains available and preserves any previously persisted mapped groups.

## Development and Testing

To run the tests for this module:
```bash
mvn test
```

## References
- [Strolch Framework](https://strolch.li)



