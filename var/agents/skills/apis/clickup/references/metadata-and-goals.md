# Custom Fields, Tags, Types, Roles, and Goals (v2)

All requests use `Authorization: $CLICKUP_PAT` without a `Bearer` prefix.

## Custom fields

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/field" | jaq .
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/space/SPACE_ID/field" | jaq .
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/folder/FOLDER_ID/field" | jaq .
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/list/LIST_ID/field" | jaq .
```

### Set a task custom field value

The body shape depends on the field type. For simple text-like fields:

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://api.clickup.com/api/v2/task/TASK_ID/field/FIELD_ID" \
  -d '{"value":"example"}' | jaq .
```

## Tags

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/space/SPACE_ID/tag" | jaq .
```

```bash
# Add tag to task
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -X POST "https://api.clickup.com/api/v2/task/TASK_ID/tag/TAG_NAME" | jaq .

# Remove tag from task
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -X DELETE "https://api.clickup.com/api/v2/task/TASK_ID/tag/TAG_NAME" | jaq .
```

## Custom task types

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/custom_item" | jaq .
```

## Custom roles

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/customroles?include_members=true" | jaq .
```

## Goals

### List goals

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/goal?include_completed=false" | jaq .
```

### Get a goal

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/goal/GOAL_ID" | jaq .
```

### Key results

Key results are returned inside `GET /api/v2/goal/GOAL_ID` (`goal.key_results`). To create, update, or delete a key result:

```bash
# Create a key result on a goal
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://api.clickup.com/api/v2/goal/GOAL_ID/key_result" \
  -d '{"name":"Key result","type":"number","steps_start":0,"steps_end":10}' | jaq .

# Update a key result
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -H "Content-Type: application/json" \
  -X PUT \
  "https://api.clickup.com/api/v2/key_result/KEY_RESULT_ID" \
  -d '{"steps_current":5,"note":"Progress update"}' | jaq .
```
