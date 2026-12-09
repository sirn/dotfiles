# Mutations

Mutations for creating and updating issues, changing issue state, assigning issues, and adding comments.

## Create Issue

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"mutation($input: IssueCreateInput!) { issueCreate(input: $input) { success issue { id identifier title url } } }","variables":{"input":{"teamId":"TEAM_ID","title":"New issue title","description":"Issue description"}}}' | jaq '.data.issueCreate'
```

If `stateId` is omitted, Linear assigns the team default backlog or triage state.

## Update Issue

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"mutation($id: String!, $input: IssueUpdateInput!) { issueUpdate(id: $id, input: $input) { success issue { id identifier title state { name } assignee { name } } } }","variables":{"id":"ENG-123","input":{"title":"Updated title","description":"Updated description"}}}' | jaq '.data.issueUpdate'
```

## Move Issue to Another State

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"mutation($id: String!, $input: IssueUpdateInput!) { issueUpdate(id: $id, input: $input) { success issue { id identifier state { id name type } } } }","variables":{"id":"ENG-123","input":{"stateId":"STATE_ID"}}}' | jaq '.data.issueUpdate'
```

## Assign Issue

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"mutation($id: String!, $input: IssueUpdateInput!) { issueUpdate(id: $id, input: $input) { success issue { id identifier assignee { id name } } } }","variables":{"id":"ENG-123","input":{"assigneeId":"USER_ID"}}}' | jaq '.data.issueUpdate'
```

## Add Comment

```bash
curl -fsS https://api.linear.app/graphql \
  -H "Authorization: $LINEAR_PAT" \
  -H "Content-Type: application/json" \
  --data '{"query":"mutation($input: CommentCreateInput!) { commentCreate(input: $input) { success comment { id body url } } }","variables":{"input":{"issueId":"ISSUE_ID","body":"Adding a comment from the API."}}}' | jaq '.data.commentCreate'
```
