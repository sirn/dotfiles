# Tasks and Comments (v2)

All requests use `Authorization: $CLICKUP_PAT` without a `Bearer` prefix.

## Tasks

### Get a task

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/task/TASK_ID" | jaq .
```

Useful query parameters:

- `include_subtasks=true`
- `include_markdown_description=true`
- `custom_fields=true`
- `custom_task_ids=true&team_id=TEAM_ID` when using custom task IDs

Example:

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/task/TASK_ID?include_subtasks=true&include_markdown_description=true" | jaq .
```

### List tasks in a list

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/list/LIST_ID/task?archived=false&subtasks=true&include_closed=false" | jaq .
```

Common filters supported by `GET /list/{list_id}/task`:

- `page`
- `order_by`
- `reverse`
- `statuses[]`
- `assignees[]`
- `watchers[]`
- `tags[]`
- `subtasks`
- `include_closed`
- `due_date_gt`, `due_date_lt`
- `date_created_gt`, `date_created_lt`
- `date_updated_gt`, `date_updated_lt`
- `date_done_gt`, `date_done_lt`
- `custom_fields`
- `custom_items[]`

### Get filtered workspace tasks

This is the main workspace-level task query in v2. It filters tasks across spaces, folders, and lists.

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/team/TEAM_ID/task?include_closed=false&page=0" | jaq .
```

Common filters supported by `GET /team/{team_Id}/task`:

- `page`
- `order_by`
- `reverse`
- `subtasks`
- `space_ids[]`
- `project_ids[]`
- `list_ids[]`
- `statuses[]`
- `assignees[]`
- `tags[]`
- `parent`
- `include_closed`
- `include_markdown_description`
- `custom_fields`
- `custom_items[]`
- `due_date_gt`, `due_date_lt`
- `date_created_gt`, `date_created_lt`
- `date_updated_gt`, `date_updated_lt`
- `date_done_gt`, `date_done_lt`

### Create or update tasks

> Always use `markdown_content` for task descriptions (both create and update). The `description` field treats content as plain text and does not render Markdown, whereas `markdown_content` renders rich text in the ClickUp UI (`markdown_description` is only a response field when `include_markdown_description=true` is passed on `GET`). If both `markdown_content` and `description` are provided, `markdown_content` takes precedence.

```bash
# Create task in a list (with Markdown description)
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://api.clickup.com/api/v2/list/LIST_ID/task" \
  -d '{"name":"New task","markdown_content":"## Overview\nDetails here."}' \
  | jaq .

# Update task (with Markdown description)
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -H "Content-Type: application/json" \
  -X PUT \
  "https://api.clickup.com/api/v2/task/TASK_ID" \
  -d '{"name":"Updated task name","markdown_content":"## Updated\nNew details."}' \
  | jaq .
```

### Task relationships

```bash
# Add dependency
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://api.clickup.com/api/v2/task/TASK_ID/dependency" \
  -d '{"depends_on":"OTHER_TASK_ID"}' | jaq .

# Link tasks
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -X POST "https://api.clickup.com/api/v2/task/TASK_ID/link/OTHER_TASK_ID" | jaq .
```

### Checklists

```bash
# Create checklist
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://api.clickup.com/api/v2/task/TASK_ID/checklist" \
  -d '{"name":"Checklist"}' | jaq .
```

### Task members

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/task/TASK_ID/member" | jaq .
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/list/LIST_ID/member" | jaq .
```

### Task attachment upload (v2)

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -F "attachment=@/path/to/file" \
  "https://api.clickup.com/api/v2/task/TASK_ID/attachment" | jaq .
```

## Comments

### Get task comments

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/task/TASK_ID/comment" | jaq .
```

Optional pagination-style params:

- `start`
- `start_id`
- `custom_task_ids=true&team_id=TEAM_ID` if using custom task IDs

### Get list comments

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/list/LIST_ID/comment" | jaq .
```

### Get view comments

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/view/VIEW_ID/comment" | jaq .
```

### Get threaded replies for a comment

```bash
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  "https://api.clickup.com/api/v2/comment/COMMENT_ID/reply" | jaq .
```

### Create comments

```bash
# Task comment
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://api.clickup.com/api/v2/task/TASK_ID/comment" \
  -d '{"comment_text":"Hello from the API","notify_all":true}' | jaq .

# Threaded reply
curl -fsS \
  -H "Authorization: $CLICKUP_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://api.clickup.com/api/v2/comment/COMMENT_ID/reply" \
  -d '{"comment_text":"Replying in thread","notify_all":true}' | jaq .
```
