# Issues, Comments, Pagination, and Filtering

Queries for reading, searching, paginating, filtering, and sorting issues, reading comments, and extracting issue identifiers from URLs.

## Issues

### Get Issue by ID or Identifier

Linear accepts UUIDs and shorthand identifiers like `ENG-123`.

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query($id: String!) { issue(id: $id) { id identifier title description state { id name type } priority priorityLabel assignee { id name } project { id name } cycle { id name number } labels { nodes { id name } } url } }","variables":{"id":"ENG-123"}}' | jaq '.data.issue'
```

Response:

```json
{
  "id": "issue-uuid",
  "identifier": "ENG-123",
  "title": "Task title",
  "description": "Task details",
  "state": { "id": "state-uuid", "name": "In Progress", "type": "started" },
  "priority": 2,
  "priorityLabel": "High",
  "assignee": { "id": "user-uuid", "name": "Jane Doe" },
  "project": { "id": "project-uuid", "name": "Project Name" },
  "cycle": { "id": "cycle-uuid", "name": "Cycle 12", "number": 12 },
  "labels": { "nodes": [{ "id": "label-uuid", "name": "bug" }] },
  "url": "https://linear.app/..."
}
```

### List Issues for a Team

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query($id: String!) { team(id: $id) { id name issues(first: 50) { nodes { id identifier title state { name type } assignee { name } updatedAt } } } }","variables":{"id":"TEAM_ID"}}' | jaq '.data.team.issues.nodes'
```

### List Incomplete Issues for a Team

Prefer this unless completed issues are explicitly requested because including completed issues returns large volumes of archived work.

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query($teamId: ID!) { issues(filter: { team: { id: { eq: $teamId } }, completedAt: { null: true } }) { nodes { id identifier title state { name type } assignee { name } } } }","variables":{"teamId":"TEAM_ID"}}' | jaq '.data.issues.nodes'
```

### Search Issues by Text

Use `searchIssues` (`issueSearch` is deprecated).

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query($term: String!) { searchIssues(term: $term, first: 50) { nodes { id identifier title state { name } assignee { name } team { key name } } } }","variables":{"term":"KEYWORD"}}' | jaq '.data.searchIssues.nodes'
```

### List Issues Assigned to Me

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query { viewer { assignedIssues(first: 50) { nodes { id identifier title state { name type } priorityLabel dueDate team { key } } } } }"}' | jaq '.data.viewer.assignedIssues.nodes'
```

### List Recently Updated Issues

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query { issues(first: 50, orderBy: updatedAt) { nodes { id identifier title updatedAt state { name } } } }"}' | jaq '.data.issues.nodes'
```

## Comments

### Get Issue Comments

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query($id: String!) { issue(id: $id) { id identifier comments(first: 50) { nodes { id body createdAt user { id name } } } } }","variables":{"id":"ENG-123"}}' | jaq '.data.issue.comments.nodes'
```

## Pagination

### Paginate Through Issues

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query($after: String) { issues(first: 50, after: $after) { nodes { id identifier title } pageInfo { hasNextPage endCursor } } }","variables":{"after":null}}' | jaq '.data.issues'
```

Use the returned `pageInfo.endCursor` as the next `after` value.

## Filtering and Sorting

### Filter Issues by Team + Assignee + Incomplete

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query($teamId: ID!, $assigneeId: ID!) { issues(filter: { team: { id: { eq: $teamId } }, assignee: { id: { eq: $assigneeId } }, completedAt: { null: true } }, orderBy: updatedAt) { nodes { id identifier title updatedAt state { name } } } }","variables":{"teamId":"TEAM_ID","assigneeId":"USER_ID"}}' | jaq '.data.issues.nodes'
```

### Filter Issues by Project

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query($projectId: ID!) { issues(filter: { project: { id: { eq: $projectId } } }) { nodes { id identifier title state { name } assignee { name } } } }","variables":{"projectId":"PROJECT_ID"}}' | jaq '.data.issues.nodes'
```

### Filter Issues by Cycle

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query($cycleId: String!) { cycle(id: $cycleId) { id name issues(first: 50) { nodes { id identifier title state { name } assignee { name } } } } }","variables":{"cycleId":"CYCLE_ID"}}' | jaq '.data.cycle.issues.nodes'
```

## Utility: Extract Issue Identifier from URL

```bash
# From https://linear.app/workspace/issue/ENG-123/fix-api-bug
# Identifier is: ENG-123

echo "https://linear.app/workspace/issue/ENG-123/fix-api-bug" | awk -F'/' '{print $(NF-1)}'
# Output: ENG-123
```
