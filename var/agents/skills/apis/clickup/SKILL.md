---
name: clickup
description: Interact with the ClickUp HTTP API using a Personal Access Token in CLICKUP_PAT. Covers v2 core resources plus v3 Docs, Chat, attachments, ACLs, and audit logs. Use the API directly, not MCP.
---

Use the ClickUp HTTP API directly instead of MCP because direct HTTP calls avoid MCP server overhead and expose the full v2 and v3 API surface.

## Authentication and base URLs

This skill uses a Personal Access Token (PAT) only:

- Read the token from `CLICKUP_PAT` (personal tokens begin with `pk_`).
- Send `Authorization: $CLICKUP_PAT` without a `Bearer` prefix because ClickUp reserves `Bearer` for OAuth tokens and rejects PATs sent with it.
- Base URLs: `https://api.clickup.com/api/v2` (core work management) and `https://api.clickup.com/api/v3` (Docs, Chat, generic attachments, ACLs, audit logs, and workspace task helpers).
- Canonical docs: `https://developer.clickup.com/`, `https://developer.clickup.com/docs/authentication`, `https://developer.clickup.com/openapi/clickup-api-v2-reference.json`, and `https://developer.clickup.com/openapi/ClickUp_PUBLIC_API_V3.yaml`.

Quick auth check:

```bash
[ -z "$CLICKUP_PAT" ] && echo "Error: CLICKUP_PAT not set" || echo "OK: CLICKUP_PAT is set"

curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/user" | jaq .
```

## References

Load only the reference file that matches your task:

| Topic | Reference | Coverage |
| --- | --- | --- |
| Workspaces and hierarchy | [references/workspaces-and-hierarchy.md](references/workspaces-and-hierarchy.md) | User, workspaces, plan, seats, spaces, folders, lists, views, shared hierarchy, templates, users, guests, groups, webhooks, and URL/ID patterns |
| Tasks and comments | [references/tasks-and-comments.md](references/tasks-and-comments.md) | Get, list, filter, create, and update tasks, relationships, checklists, members, v2 attachments, comments, and threaded replies |
| Metadata and goals | [references/metadata-and-goals.md](references/metadata-and-goals.md) | Custom fields, tags, custom task types, custom roles, goals, and key results |
| Time tracking | [references/time-tracking.md](references/time-tracking.md) | Time entries by date range, active timer, entry history, start and stop timers, and legacy task time |
| v3 Docs, Chat, and admin | [references/v3-docs-chat-admin.md](references/v3-docs-chat-admin.md) | v3 Docs and pages, Chat channels and messages, generic attachments, privacy/ACLs, and audit logs |

## Hierarchy and discovery flow

ClickUp organizes work from top to bottom as: workspace (`team_id` / `workspace_id`) -> space -> folder (optional) -> list -> task -> subtask. Views can attach at the workspace, space, folder, or list level.

When IDs are unknown, discover them in this order:

1. Get the authorized user (`GET /api/v2/user`).
2. List workspaces (`GET /api/v2/team`).
3. List spaces in a workspace (`GET /api/v2/team/TEAM_ID/space?archived=false`).
4. List folders and folderless lists in a space.
5. List lists in a folder.
6. List views if needed.
7. Query tasks, comments, docs, chat, or time entries.

## Common request conventions

- ID naming: ClickUp uses both `team_id` and `workspace_id` across docs and specs, and both refer to the same top-level workspace identifier. The v2 spec also mixes `team_id` and `team_Id` in path templates. Treat them as the same value.
- ID formats: Workspace, space, folder, list, and view IDs are numeric strings. Task IDs are short alphanumeric strings. Custom task IDs require `custom_task_ids=true&team_id=TEAM_ID`.
- Pagination: v2 uses zero-based page pagination (`page=0`, `page=1`) plus resource-specific filters. v3 uses cursor pagination (`limit`, `cursor`, and sometimes `next_cursor`).
- Error handling: Use `curl -fsS` so HTTP failures surface immediately.

| Status | Meaning                       |
| ------ | ----------------------------- |
| `200`  | Success                       |
| `201`  | Created                       |
| `400`  | Bad request or invalid params |
| `401`  | Unauthorized or invalid PAT   |
| `403`  | Forbidden                     |
| `404`  | Not found                     |
| `429`  | Rate limited                  |
| `5xx`  | Server error                  |

## Critical gotchas

- Task descriptions: Always use `markdown_content` when creating or updating tasks. The `description` field treats input as plain text and does not render Markdown (`markdown_description` is only a `GET` response field when `include_markdown_description=true` is passed). If both are provided, `markdown_content` takes precedence.
- Docs paths: Use workspace-scoped v3 endpoints (`/api/v3/workspaces/WORKSPACE_ID/docs`) instead of `/workflow/.../doc` URLs because those are internal UI routes and return 404 on the public API.
- API version split: Use v2 for core work items (tasks, hierarchy, comments, custom fields, tags, goals, time tracking, templates, webhooks) and v3 for Docs, Chat, generic attachments, ACLs, and audit logs. Requests sent to the wrong version return 404.
- Free-text search: There is no general v2 free-text task search endpoint. Use workspace or list filters, or fetch and filter client-side.

## Best practices

1. Use PAT authentication with `Authorization: $CLICKUP_PAT` and no `Bearer` prefix because ClickUp reserves `Bearer` for OAuth tokens.
2. Use the HTTP API directly instead of MCP because direct calls avoid MCP overhead and expose the full v2 and v3 API surface.
3. Start with hierarchy discovery (workspace, space, folder or list, then task, view, doc, or channel) because most endpoints require parent IDs before you can query child resources.
4. Use v2 for core work items and v3 for Docs, Chat, ACLs, and Audit Logs because requests sent to the wrong API version return 404.
5. Default to incomplete tasks unless the user explicitly asks for completed or closed ones because closed tasks inflate responses and add noise.
6. Add `custom_task_ids=true&team_id=TEAM_ID` when querying by custom task IDs because ClickUp otherwise treats the value as a standard task ID and returns 404.
7. Filter tasks using workspace or list query parameters, or fetch and filter client-side, because v2 has no general free-text task search endpoint.
8. Pass `content_format=text/md` or `text/plain` when reading or writing Docs content and Chat messages.
9. Use `markdown_content` for task descriptions on create and update because `description` renders as plain text and `markdown_description` is only a `GET` response field.
10. Perform creating, editing, deleting, ACL, and webhook mutations only when explicitly requested because they change live workspace state and permissions for other users and cannot always be undone automatically.
