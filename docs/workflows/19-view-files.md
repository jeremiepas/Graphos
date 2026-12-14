# 19 — View files

> Drop `graphos-out/views/<id>.json`, run `graphos serve`, pick the view in `graph.html`.

Render a small graph you already have — an LLM's hypothesis, a script's output, a query dump
from another tool — in the Graphos viewer without running the pipeline. The file is read as it
is on every request; nothing is generated beside it (openspec change `json-graph-web-view`).

## 1. Write the file

Put one JSON file per view directly in the `views/` sub-directory of the served output
directory. The file name without `.json` is the view id: letters, digits, `.`, `_` and `-`,
starting with a letter or digit, at most 128 characters, no `..`.

vis-network shape (canonical):

```json
{
  "title": "Auth hypothesis",
  "nodes": [
    { "id": "Login form", "group": "ui" },
    { "id": "Session", "label": "Session store", "kind": "Module", "source_file": "src/session.ts" }
  ],
  "edges": [
    { "from": "Login form", "to": "Session", "relation": "creates" }
  ]
}
```

Cytoscape.js shape (converted to the shape above by the server):

```json
{
  "elements": [
    { "data": { "id": "Login form" } },
    { "data": { "id": "Session", "parent": "backend" } },
    { "data": { "source": "Login form", "target": "Session", "relation": "creates" } }
  ]
}
```

`elements` may also be `{"nodes": [...], "edges": [...]}`. An element is an edge when its
`group` is `"edges"` or, without `group`, when its `data` has `source` and `target`.

```bash
mkdir -p graphos-out/views
cp auth-hypothesis.json graphos-out/views/
```

## 2. Defaults and kept fields

| Field | Rule |
|-------|------|
| node `id`, edge `from`/`to` | required non-empty strings; names with spaces are fine; numbers are refused |
| node `label` | defaults to the `id` |
| edge `relation` | defaults to `related` |
| view `title` | defaults to the view id |
| node `title`, `group`, `kind`, `source_file`; edge `label` | kept when present; a number or boolean is kept as text |
| any other field | ignored |

In Cytoscape.js files, `data.parent` (or the element's `classes`, an array being joined with
spaces) becomes the node's `group`, and `data.name` is the label when `data.label` is absent.
The viewer shows `group` as the node kind and renders a view flat (no community overview).

## 3. Serve and open

```bash
graphos serve --dir graphos-out --port 8080
curl -s http://localhost:8080/api/views
curl -s 'http://localhost:8080/api/view?id=auth-hypothesis'
```

Open `http://localhost:8080/graph.html`: the **View** selector in the header lists the pipeline
graph first, then each view with its node and edge counts. Choosing a view renders it on the
same canvas (search, facets and the detail panel work on the view); choosing the pipeline graph
brings the embedded graph back. The selector needs a graphos-studio bundle that ships
`view-selector.js`; opened from `file://`, or served without views, the page is unchanged.

## 4. When a file is refused

The catalog lists a broken file with `valid: false` and its error (the selector shows it
disabled, the error as tooltip); `GET /api/view` answers:

| Status | Cause |
|--------|-------|
| 400 | missing id, or an id that is not a valid file stem (`../x`, `a/b`, `.hidden`) |
| 404 | no such file, or a symbolic link (links are never followed) |
| 413 | file larger than 8 MiB |
| 422 | not JSON, nesting deeper than 64, more than 20,000 nodes or 50,000 edges, neither `nodes` nor `elements` (or both), empty `nodes`, missing/empty/non-string id, duplicate node id, edge to an unknown node |

The 422 message names the element: for example
`edges[0].to names the unknown node "ghost"` or `nodes[1].id must be a non-empty string`.
