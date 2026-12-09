---
name: asana
description: Interact with the Asana REST API using a Personal Access Token in ASANA_PAT. Covers core work management plus portfolios, goals, status updates, webhooks, events, audit logs, attachments, batch requests, jobs, and newer API families.
---

Interact with the Asana REST API directly using a Personal Access Token:

- Store the token in `ASANA_PAT`.
- Send it in the `Authorization: Bearer $ASANA_PAT` header.
- Never hardcode credentials because tokens in commands or files can leak into logs and git history.

## Canonical references

- Main REST reference: `https://developers.asana.com/reference/rest-api-reference`
- Raw OpenAPI spec: `https://raw.githubusercontent.com/Asana/openapi/master/defs/asana_oas.yaml`
- Base URL: `https://app.asana.com/api/1.0`

## Quick auth check

```bash
[ -z "$ASANA_PAT" ] && echo "Error: ASANA_PAT not set" || echo "OK: ASANA_PAT is set"

curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/workspaces" | jaq .
```

## References

Load only the reference file that matches your current task:

| Topic | Reference File |
| --- | --- |
| Workspaces, users, teams, projects, sections, and URL GID extraction | [references/workspaces-projects.md](references/workspaces-projects.md) |
| Tasks, subtasks, workspace search, stories/comments, tags, custom fields, and attachments | [references/tasks-stories-fields.md](references/tasks-stories-fields.md) |
| Portfolios, goals, status updates, project statuses, user task lists, and time tracking entries | [references/planning-tracking.md](references/planning-tracking.md) |
| Webhooks, resource and workspace events, audit logs, batch API, jobs, exports, and extra spec families | [references/events-batch-exports.md](references/events-batch-exports.md) |

## Core API conventions

- Response shape: Most responses wrap the payload in `{ "data": { ... } }`. List endpoints return `{ "data": [ ... ], "next_page": { ... } }`.
- Request shape: Most JSON create and update endpoints require a top-level `{ "data": { ... } }` object.
- String GIDs: Asana uses string GIDs everywhere (workspaces, users, teams, projects, tasks, portfolios, goals). In typical web URLs (`https://app.asana.com/0/PROJECT_GID/TASK_GID`), the Task GID is the last path segment and the Project GID is the second-to-last segment.
- Output options: Pass `opt_fields=field1,field2,...` to request specific fields because many endpoints return compact objects by default. Pass `opt_pretty=true` for formatted JSON.
- Pagination: Use `limit` (1 to 100) and `offset`. Treat `offset` as an opaque cursor token returned by the previous page, not a numeric index, because guessed offsets fail or skip results.

## Recommended discovery flow

When IDs are unknown, discover them in this order:

1. List workspaces.
2. List users and teams in the workspace.
3. List projects in the workspace or team.
4. List sections in a project.
5. List tasks in the project or section.
6. Query stories, tags, custom fields, attachments, portfolios, or goals.

## Error handling and rate limits

| Status | Meaning                                                          |
| ------ | ---------------------------------------------------------------- |
| `200`  | Success                                                          |
| `201`  | Created                                                          |
| `400`  | Bad request                                                      |
| `401`  | Unauthorized or invalid PAT                                      |
| `402`  | Payment required (for example, add-on-only time tracking fields) |
| `403`  | Forbidden                                                        |
| `404`  | Not found                                                        |
| `412`  | Invalid or expired sync token for events                         |
| `429`  | Rate limited                                                     |
| `5xx`  | Server error                                                     |

Use `curl -fsS` to fail fast and surface HTTP errors immediately.

## Critical gotchas

- Asana has no separate comments endpoint. Read and create task comments through `/tasks/{task_gid}/stories`.
- Resource events expire sync tokens with `412` and cap a single sync token at 100 events for resources and 1,000 events for workspaces.
- Batch actions ignore or reject query strings inside `relative_path`. Put standard parameters in `data` and pagination or field options in `options`.
- Time tracking fields `description`, `billable_status`, and `categories` require the Timesheets and Budgets add-on and return `402 Payment Required` without it.

## Best practices

1. Send `Authorization: Bearer $ASANA_PAT` on every request because Asana rejects raw token headers without the `Bearer` prefix with `401 Unauthorized`.
2. Wrap JSON request payloads in a top-level `data` object because create and update endpoints reject unwrapped bodies with `400 Bad Request`.
3. Use `opt_fields` aggressively to request only the fields you need and avoid over-fetching.
4. Treat pagination `offset` values as opaque cursor tokens rather than numeric indexes because manually incremented offsets break pagination.
5. Default to incomplete tasks unless the user asks for completed ones because completed tasks add noise and inflate response payloads.
6. Use workspace task search when IDs are unknown and you need to find tasks by text or filters.
7. Use `/tasks/{task_gid}/stories` for task comments because Asana has no separate comments endpoint.
8. Poll `/jobs/{job_gid}` for asynchronous workflows such as exports.
9. Prefer events and webhooks over polling to sync data without repeatedly requesting large collections.
