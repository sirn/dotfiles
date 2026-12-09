---
name: linear
description: Interact with Linear GraphQL API for issues, teams, projects, and workflow data using LINEAR_PAT environment variable.
---

Linear GraphQL API reference for common operations.

## Prerequisites

- `LINEAR_PAT` environment variable containing a valid Linear Personal API Key. Never hardcode it because keys in commands or files can leak into logs and git history.

Make sure that `LINEAR_PAT` is set before you run a query:

```bash
[ -z "$LINEAR_PAT" ] && echo "Error: LINEAR_PAT not set" || echo "OK: LINEAR_PAT is set"
```

## Base URL and Authentication

Send all GraphQL POST requests to `https://api.linear.app/graphql` with the raw `LINEAR_PAT` token in the `Authorization` header (do not add a `Bearer` prefix):

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query { viewer { id name email } }"}' | jaq '.data.viewer'
```

For OAuth, use `Authorization: Bearer <ACCESS_TOKEN>`, but prefer `LINEAR_PAT` for this skill because Personal API Keys do not require a token refresh flow.

## GraphQL Conventions

- Most list fields return connections with `nodes` and `pageInfo`.
- Pagination uses `first` and `after` (pass the returned `pageInfo.endCursor` as the next `after` value).
- Filtering uses `filter`, and sorting uses `orderBy`.
- Pipe JSON responses through `jaq` to extract `.data.*` fields.
- GraphQL responses can return HTTP `200` with an `errors` array.

## Common ID Patterns

- Most Linear entities use UUIDs (for example, `80c49302-0141-4911-b464-824a9ae6bd8f`).
- Issues also use shorthand identifiers like `ENG-123`, and many queries accept either format.
- Copy UUIDs in the Linear UI with `Cmd/Ctrl+K` -> `Copy model UUID`.

## References

Load only the reference file that matches your current task:

| Topic | Reference File |
| --- | --- |
| Viewer, organization, teams, workflow states, users, projects, cycles, and issue labels | [references/workspace-and-planning.md](references/workspace-and-planning.md) |
| Reading, searching, paginating, filtering, and sorting issues, reading comments, and URL ID extraction | [references/issues.md](references/issues.md) |
| Creating and updating issues, changing issue state, assigning issues, and adding comments | [references/mutations.md](references/mutations.md) |

## Error Handling

| Status | Meaning                              |
| ------ | ------------------------------------ |
| `200`  | Success or partial GraphQL success   |
| `400`  | Bad request / invalid GraphQL        |
| `401`  | Unauthorized (invalid token)         |
| `403`  | Forbidden (insufficient permissions) |
| `404`  | Not found                            |
| `429`  | Rate limit exceeded                  |
| `5xx`  | Server error                         |

Also inspect `.errors` in the JSON body even when HTTP status is `200` because GraphQL endpoints return HTTP 200 for query-level and partial failures.

## Best Practices

1. Default to incomplete issues with `completedAt: { null: true }` unless completed ones are requested because archived work adds noise and inflates payloads.
2. Start with `searchIssues` when IDs are unknown because text search avoids paginating through every team or project to find a match.
3. Keep GraphQL field selections minimal to reduce payload size.
4. Paginate large result sets with `first` and `after` because Linear caps single-page responses and silently omits remaining items.
5. Prefer team-scoped queries because filtering by team avoids scanning unrelated teams, which reduces noise and keeps responses within pagination and complexity limits.
6. Inspect the `errors` array because GraphQL can partially succeed even with HTTP 200.
7. Prefer filtering, sorting by `updatedAt`, or webhooks over polling per issue because per-issue polling exhausts API rate limits and complexity budgets.
