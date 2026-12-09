# Workspaces, Hierarchy, Users, Templates, and Webhooks (v2)

All requests use `Authorization: $CLICKUP_PAT` without a `Bearer` prefix. `TEAM_ID` and `WORKSPACE_ID` refer to the same top-level workspace identifier.

## Authorized user and workspaces

### Get authorized user

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/user" | jaq .
```

### List authorized workspaces

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team" | jaq '.teams'
```

### Get workspace plan

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/plan" | jaq .
```

### Get workspace seats

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/seats" | jaq .
```

## Hierarchy: spaces, folders, lists, views

### List spaces in a workspace

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/space?archived=false" | jaq .
```

### Get a space

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/space/SPACE_ID" | jaq .
```

### List folders in a space

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/space/SPACE_ID/folder?archived=false" | jaq .
```

### Get a folder

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/folder/FOLDER_ID" | jaq .
```

### List folderless lists in a space

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/space/SPACE_ID/list?archived=false" | jaq .
```

### List lists in a folder

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/folder/FOLDER_ID/list?archived=false" | jaq .
```

### Get a list

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/list/LIST_ID" | jaq .
```

### List views

```bash
# Workspace / Everything views
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/view" | jaq .

# Space views
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/space/SPACE_ID/view" | jaq .

# Folder views
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/folder/FOLDER_ID/view" | jaq .

# List views
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/list/LIST_ID/view" | jaq .
```

### Get a view or its tasks

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/view/VIEW_ID" | jaq .
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/view/VIEW_ID/task" | jaq .
```

## Shared hierarchy, templates, users, guests, groups

### Shared hierarchy

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/shared" | jaq .
```

### Templates

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/taskTemplate?page=0" | jaq .
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/list_template" | jaq .
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/folder_template" | jaq .
```

### Users, guests, groups

```bash
# User details in workspace
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/user/USER_ID" | jaq .

# Guest details in workspace
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/guest/GUEST_ID" | jaq .

# List user groups (team_id is required)
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/group?team_id=TEAM_ID" | jaq .
```

## Webhooks

### List workspace webhooks

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/webhook" | jaq .
```

### Create a webhook

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://api.clickup.com/api/v2/team/TEAM_ID/webhook" \
  -d '{"endpoint":"https://example.com/clickup-webhook","events":["taskCreated"]}' | jaq .
```

## Common URL and ID patterns

- Workspace IDs are numeric strings
- Space, folder, list, and view IDs are numeric strings
- Task IDs can be short alphanumeric IDs
- Custom task IDs require `custom_task_ids=true&team_id=TEAM_ID`
- Docs and chat resources use `workspace_id` in v3

### Extract a task ID from a ClickUp task URL

```bash
echo "https://app.clickup.com/t/123456/86abc4d12" | sed 's#.*/##'
# => 86abc4d12
```
