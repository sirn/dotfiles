# Workspace and Planning Queries

Queries for viewer, organization, teams, workflow states, users, projects, cycles, and issue labels.

## Viewer

### Get Current User

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query { viewer { id name displayName email active } }"}' | jaq '.data.viewer'
```

### Get Viewer Organization

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query { organization { id name urlKey } }"}' | jaq '.data.organization'
```

## Teams

### List Teams

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query { teams { nodes { id key name description } } }"}' | jaq '.data.teams.nodes'
```

Response:

```json
[
  {
    "id": "team-uuid",
    "key": "ENG",
    "name": "Engineering",
    "description": "Engineering team"
  }
]
```

### Get Team by ID

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query($id: String!) { team(id: $id) { id key name description } }","variables":{"id":"TEAM_ID"}}' | jaq '.data.team'
```

### Get Team States

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query($id: String!) { team(id: $id) { id name states { nodes { id name type position } } } }","variables":{"id":"TEAM_ID"}}' | jaq '.data.team.states.nodes'
```

## Users

### List Users

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query { users { nodes { id name displayName email active } } }"}' | jaq '.data.users.nodes'
```

### Search Users by Name

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query($name: String!) { users(filter: { name: { containsIgnoreCase: $name } }) { nodes { id name displayName email } } }","variables":{"name":"KEYWORD"}}' | jaq '.data.users.nodes'
```

## Projects

### List Projects

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query { projects { nodes { id name slugId status { id name type } progress targetDate } } }"}' | jaq '.data.projects.nodes'
```

### Get Project

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query($id: String!) { project(id: $id) { id name slugId description status { id name type } progress startDate targetDate url } }","variables":{"id":"PROJECT_ID"}}' | jaq '.data.project'
```

### Get Project Issues

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query($id: String!) { project(id: $id) { id name issues(first: 50) { nodes { id identifier title state { name type } assignee { name } } } } }","variables":{"id":"PROJECT_ID"}}' | jaq '.data.project.issues.nodes'
```

## Cycles

### List Cycles

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query { cycles { nodes { id number name startsAt endsAt completedAt team { id key name } } } }"}' | jaq '.data.cycles.nodes'
```

### List Cycles for Team

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query($teamId: ID!) { cycles(filter: { team: { id: { eq: $teamId } } }) { nodes { id number name startsAt endsAt completedAt } } }","variables":{"teamId":"TEAM_ID"}}' | jaq '.data.cycles.nodes'
```

## Labels

### List Labels

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"query { issueLabels { nodes { id name color description team { key name } } } }"}' | jaq '.data.issueLabels.nodes'
```
