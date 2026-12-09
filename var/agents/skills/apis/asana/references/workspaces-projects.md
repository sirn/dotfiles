# Workspaces, Users, Teams, Projects, and Sections

Endpoint recipes for navigating Asana organizational hierarchy, projects, sections, and extracting GIDs from Asana web URLs.

## Workspaces, users, and teams

### List workspaces

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/workspaces" | jaq '.data'
```

### List users

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/users" | jaq '.data'
```

### Get a user

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/users/USER_GID" | jaq '.data'
```

### List users in a workspace or organization

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/workspaces/WORKSPACE_GID/users" | jaq '.data'
```

### List teams in a workspace

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/workspaces/WORKSPACE_GID/teams" | jaq '.data'
```

### Get a team

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/teams/TEAM_GID" | jaq '.data'
```

### List users in a team

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/teams/TEAM_GID/users" | jaq '.data'
```

## Projects and sections

### List projects

```bash
# Workspace-scoped
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/workspaces/WORKSPACE_GID/projects" | jaq '.data'

# Team-scoped
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/teams/TEAM_GID/projects" | jaq '.data'

# Generic projects endpoint with filters
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/projects?workspace=WORKSPACE_GID" | jaq '.data'
```

### Get a project

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/projects/PROJECT_GID" | jaq '.data'
```

### Create or update a project

```bash
# Create in workspace
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://app.asana.com/api/1.0/workspaces/WORKSPACE_GID/projects" \
  -d '{"data":{"name":"Project Name"}}' | jaq '.data'

# Update
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  -H "Content-Type: application/json" \
  -X PUT \
  "https://app.asana.com/api/1.0/projects/PROJECT_GID" \
  -d '{"data":{"name":"Updated Project Name"}}' | jaq '.data'
```

### List sections in a project

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/projects/PROJECT_GID/sections" | jaq '.data'
```

### Create a section in a project

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://app.asana.com/api/1.0/projects/PROJECT_GID/sections" \
  -d '{"data":{"name":"To Do"}}' | jaq '.data'
```

## Common URL and ID patterns

In typical Asana resource URLs (`https://app.asana.com/0/PROJECT_GID/TASK_GID`), the Task GID is the last path segment and the Project GID is the second-to-last segment.

```bash
echo "https://app.asana.com/0/123456789/9876543210" | sed 's#.*/##'
# => 9876543210

echo "https://app.asana.com/0/123456789/9876543210" | awk -F'/' '{print $(NF-1)}'
# => 123456789
```
