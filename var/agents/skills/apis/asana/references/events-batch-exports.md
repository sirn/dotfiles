# Webhooks, Events, Audit Logs, Batch API, Jobs, and Exports

Endpoint recipes for eventing, incremental sync, audit logs, batch requests, asynchronous jobs, exports, and the full list of additional OpenAPI resource families.

## Webhooks

### List webhooks

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/webhooks?workspace=WORKSPACE_GID" | jaq '.data'
```

`workspace` is required and `resource` is an optional filter.

### Create a webhook

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://app.asana.com/api/1.0/webhooks" \
  -d '{"data":{"resource":"PROJECT_GID","target":"https://example.com/asana-webhook"}}' | jaq '.data'
```

The schema also supports webhook `filters`.

## Events

The Asana events API supports incremental sync using a sync token.

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/events?resource=PROJECT_GID" | jaq .
```

Reuse the returned `sync` token on the next request:

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/events?resource=PROJECT_GID&sync=SYNC_TOKEN" | jaq .
```

There is also a workspace-scoped events endpoint:

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/workspaces/WORKSPACE_GID/events" | jaq .
```

Important notes from the official reference:

- Resource events use a `sync` token for incremental updates. If the token is too old, Asana returns `412`.
- Event streams cap a single sync token at 100 events for resources and 1,000 events for workspaces.

## Audit log events

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/workspaces/WORKSPACE_GID/audit_log_events" | jaq '.data'
```

## Batch API

Batch lets you send multiple requests in one HTTP call.

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://app.asana.com/api/1.0/batch" \
  -d '{
    "data": {
      "actions": [
        {
          "method": "get",
          "relative_path": "/tasks/TASK_GID_1",
          "options": {"fields": ["name", "completed"]}
        },
        {
          "method": "get",
          "relative_path": "/tasks/TASK_GID_2",
          "options": {"fields": ["name", "completed"]}
        }
      ]
    }
  }' | jaq '.data'
```

Batch action parameters:

- Keep query parameters out of `relative_path` (which is relative to `/api/1.0`) because Asana ignores or rejects inline query strings in batch actions.
- Place standard parameters in `data`, and pagination or output configurations in `options`.

## Jobs

Poll long-running jobs returned by asynchronous APIs such as exports and large operations:

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/jobs/JOB_GID" | jaq '.data'
```

## Exports

The API includes endpoints such as `POST /exports/graph`, `POST /exports/resource`, and `POST /organization_exports`. These endpoints typically return asynchronous jobs that you poll through job or export endpoints.

## Additional API families in the official spec

The current Asana OpenAPI specification also includes these resource families:

- Access requests
- Allocations
- Budgets
- Custom field settings
- Custom types
- Memberships
- Ooo entries
- Organization exports
- Portfolio memberships
- Project briefs
- Project memberships
- Project portfolio settings
- Project templates
- Rates
- Reactions
- Roles
- Rules
- SSPM
- Task templates
- Team memberships
- Time periods
- Time tracking categories
- Timesheet approval statuses
- Typeahead
- Workspace memberships
