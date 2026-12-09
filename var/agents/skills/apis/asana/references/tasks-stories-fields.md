# Tasks, Stories, Tags, Custom Fields, and Attachments

Endpoint recipes for tasks, subtasks, workspace task search, comments (stories), tags, custom fields, and file or external attachments.

## Tasks

### Get a task

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/tasks/TASK_GID" | jaq '.data'
```

Use `opt_fields` to request specific fields:

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/tasks/TASK_GID?opt_fields=name,completed,assignee.name,due_on,projects.name,tags.name,custom_fields.name,custom_fields.display_value" | jaq '.data'
```

### List tasks in a project or section

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/projects/PROJECT_GID/tasks" | jaq '.data'
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/sections/SECTION_GID/tasks" | jaq '.data'
```

### Search tasks in a workspace

This is Asana's main workspace-level search endpoint.

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/workspaces/WORKSPACE_GID/tasks/search?completed=false&assignee.any=me" | jaq '.data'
```

Commonly used search filters:

- `text`
- `assignee.any`, `assignee.not`
- `projects.any`, `projects.not`, `projects.all`
- `sections.any`, `sections.not`, `sections.all`
- `tags.any`, `tags.not`, `tags.all`
- `completed`
- `is_subtask`
- `due_on`
- `due_on.before`
- `due_on.after`
- `modified_at.before`
- `modified_at.after`
- `created_at.before`
- `created_at.after`

### Create a task

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://app.asana.com/api/1.0/tasks" \
  -d '{"data":{"name":"New task","workspace":"WORKSPACE_GID"}}' | jaq '.data'
```

Common task creation fields from the schema:

- `name`
- `workspace`
- `assignee`
- `projects`
- `tags`
- `notes`
- `html_notes`
- `due_on`
- `due_at`
- `start_on`
- `start_at`
- `custom_fields`
- `parent`
- `followers`

### Update a task

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  -H "Content-Type: application/json" \
  -X PUT \
  "https://app.asana.com/api/1.0/tasks/TASK_GID" \
  -d '{"data":{"name":"Updated task","completed":false}}' | jaq '.data'
```

### Subtasks

```bash
# List subtasks
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/tasks/TASK_GID/subtasks" | jaq '.data'

# Create subtask
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://app.asana.com/api/1.0/tasks/TASK_GID/subtasks" \
  -d '{"data":{"name":"Subtask name"}}' | jaq '.data'
```

## Stories and comments

In Asana, comments are stories.

### Get task stories

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/tasks/TASK_GID/stories" | jaq '.data'
```

### Create a comment on a task

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  -H "Content-Type: application/json" \
  -X POST \
  "https://app.asana.com/api/1.0/tasks/TASK_GID/stories" \
  -d '{"data":{"text":"Hello from the API"}}' | jaq '.data'
```

The schema also supports `html_text` for formatted comments.

## Tags and custom fields

### List tags in a workspace

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/workspaces/WORKSPACE_GID/tags" | jaq '.data'
```

### Get a tag or its tasks

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/tags/TAG_GID" | jaq '.data'
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/tags/TAG_GID/tasks" | jaq '.data'
```

### List custom fields in a workspace

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/workspaces/WORKSPACE_GID/custom_fields" | jaq '.data'
```

### Get custom field settings for a project

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/projects/PROJECT_GID/custom_field_settings" | jaq '.data'
```

Other custom field settings endpoints exist for portfolios, goals, and teams.

## Attachments

### List attachments on an object

`parent` is required and can point to a task, project, or project brief.

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/attachments?parent=TASK_GID" | jaq '.data'
```

### Get an attachment

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  "https://app.asana.com/api/1.0/attachments/ATTACHMENT_GID" | jaq '.data'
```

### Upload an attachment

```bash
curl -fsS \
  -H "Authorization: Bearer $ASANA_PAT" \
  -F "parent=TASK_GID" \
  -F "file=@/path/to/file.pdf;type=application/pdf" \
  "https://app.asana.com/api/1.0/attachments" | jaq '.data'
```

The attachment API also supports external attachments via `resource_subtype=external`, `parent`, `name`, and `url`.
