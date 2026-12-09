# Portfolios, Goals, Statuses, User Task Lists, and Time Tracking

Endpoint recipes for higher-level planning, reporting, personal task lists, and time tracking entries.

## Portfolios

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/portfolios?workspace=WORKSPACE_GID" | jaq '.data'
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/portfolios/PORTFOLIO_GID" | jaq '.data'
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/portfolios/PORTFOLIO_GID/items" | jaq '.data'
```

## Goals

Goal relationships are also part of the official planning API.

```bash
# Filter goals by workspace / team / portfolio / project / task
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/goals?workspace=WORKSPACE_GID" | jaq '.data'

# Get goal
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/goals/GOAL_GID" | jaq '.data'
```

## Status updates

```bash
# parent can be a project, goal, or portfolio
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/status_updates?parent=PARENT_GID" | jaq '.data'
```

## Project statuses

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/projects/PROJECT_GID/project_statuses" | jaq '.data'
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/project_statuses/PROJECT_STATUS_GID" | jaq '.data'
```

## User task lists

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/user_task_lists/USER_TASK_LIST_GID" | jaq '.data'
```

You can also navigate from a user (`workspace` is required):

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/users/USER_GID/user_task_list?workspace=WORKSPACE_GID" | jaq '.data'
```

## Time tracking entries

### List time tracking entries for a task

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/tasks/TASK_GID/time_tracking_entries" | jaq '.data'
```

### Create a time tracking entry for a task

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://app.asana.com/api/1.0/tasks/TASK_GID/time_tracking_entries" \
  -d '{"data":{"duration_minutes":30,"entered_on":"2026-10-25"}}' | jaq '.data'
```

The schema also supports `attributable_to` and `assignee`, plus `description`, `billable_status`, and `categories`. The fields `description`, `billable_status`, and `categories` require the Timesheets and Budgets add-on, and passing them without it returns `402 Payment Required`.
