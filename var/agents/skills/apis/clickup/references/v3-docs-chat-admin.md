# Docs, Chat, Attachments, ACLs, and Audit Logs (v3)

All requests use `Authorization: $CLICKUP_PAT` without a `Bearer` prefix. v3 endpoints use `WORKSPACE_ID` (the same numeric value as `TEAM_ID` in v2) and cursor pagination (`limit`, `cursor`, and sometimes `next_cursor`).

## Docs API (v3)

Docs live in v3. Use workspace-scoped v3 endpoints instead of `/workflow/.../doc` URLs because those paths are internal UI routes and return 404 on the public API.

### Search docs in a workspace

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/docs?archived=false&deleted=false&limit=50" | jaq .
```

Useful filters:

- `id`
- `creator`
- `deleted`
- `archived`
- `parent_id`
- `parent_type`
- `limit`
- `cursor`
- `next_cursor`

### Fetch a doc

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/docs/DOC_ID" | jaq .
```

### Get doc page listing

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/docs/DOC_ID/page_listing?max_page_depth=10" | jaq .
```

### Get doc pages

`content_format` supports `text/md` and `text/plain`.

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/docs/DOC_ID/pages?content_format=text/md" | jaq .
```

### Get a specific page

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/docs/DOC_ID/pages/PAGE_ID?content_format=text/md" | jaq .
```

### Create docs/pages

```bash
# Create a doc
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/docs" \
  -d '{"name":"New doc"}' | jaq .

# Create a page
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/docs/DOC_ID/pages" \
  -d '{"name":"New page"}' | jaq .
```

## Chat API (v3)

### List chat channels

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/chat/channels?limit=50" | jaq .
```

Useful filters:

- `description_format=text/md|text/plain`
- `cursor`
- `limit`
- `is_follower=true`
- `include_closed=true`
- `with_message_since=<timestamp>`
- `channel_types=<value>`

### Get a channel

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/chat/channels/CHANNEL_ID" | jaq .
```

### Get channel followers or members

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/chat/channels/CHANNEL_ID/followers" | jaq .
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/chat/channels/CHANNEL_ID/members" | jaq .
```

### Get channel messages

`content_format` supports `text/md` and `text/plain`.

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/chat/channels/CHANNEL_ID/messages?limit=50&content_format=text/md" | jaq .
```

### Get replies or reactions for a message

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/chat/messages/MESSAGE_ID/replies?content_format=text/md" | jaq .
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/chat/messages/MESSAGE_ID/reactions" | jaq .
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/chat/messages/MESSAGE_ID/tagged_users" | jaq .
```

### Send a message

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/chat/channels/CHANNEL_ID/messages" \
  -d '{"type":"message","content":"Hello from the API","content_format":"text/plain"}' | jaq .
```

## Generic attachments API (v3)

### List attachments for a supported entity

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/ENTITY_TYPE/ENTITY_ID/attachments?limit=50" | jaq .
```

### Upload an attachment to a supported entity

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -F "attachment=@/path/to/file" \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/ENTITY_TYPE/ENTITY_ID/attachments" | jaq .
```

## Privacy / ACLs (v3)

### Update access control on an object or location

The v3 schema supports `private` and `entries`.

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -H "Content-Type: application/json" \
  -X PATCH \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/OBJECT_TYPE/OBJECT_ID/acls" \
  -d '{"private":true}' | jaq .
```

See the v3 spec for the exact body shape for the target object type.

## Audit logs (v3)

### Query workspace audit logs

The audit logs endpoint is a `POST` in v3 (`applicability` values include `auth-and-security`, `user-activity`, `hierarchy-activity`, `custom-fields`, `agent-settings-activity`, `other-activity`).

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://api.clickup.com/api/v3/workspaces/WORKSPACE_ID/auditlogs" \
  -d '{"applicability":"auth-and-security"}' | jaq .
```
