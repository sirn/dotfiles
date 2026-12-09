# Time Tracking (v2)

All requests use `Authorization: $CLICKUP_PAT` without a `Bearer` prefix.

## Get time entries in a date range

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/time_entries?start_date=START_MS&end_date=END_MS" | jaq .
```

Useful filters:

- `assignee`
- `space_id`
- `folder_id`
- `list_id`
- `task_id`
- `is_billable`
- `include_task_tags=true`
- `include_location_names=true`
- `include_approval_history=true`
- `include_approval_details=true`

## Get the currently running time entry

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/time_entries/current" | jaq .
```

## Get a single time entry or its history

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/time_entries/TIMER_ID" | jaq .
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/time_entries/TIMER_ID/history" | jaq .
```

## Start or stop a timer

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://api.clickup.com/api/v2/team/TEAM_ID/time_entries/start" \
  -d '{"description":"Working on task"}' | jaq .

curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://api.clickup.com/api/v2/team/TEAM_ID/time_entries/stop" \
  -d '{}' | jaq .
```

## Legacy task time tracking endpoints

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/task/TASK_ID/time" | jaq .
```
