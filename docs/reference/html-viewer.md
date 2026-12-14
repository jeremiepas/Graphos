# HTML viewer: navigation reference

`graph.html` is the document `graphos` writes beside `graph.json`. Its viewer
script (`viewer.js`, `viewer.css` and the vendored renderer) comes from the
`graphos-studio` bundle: `graphos serve` serves it, and a `file://` copy needs
those files beside the document. This page lists how the viewer is navigated:
the address in the URL, Back and Forward, the breadcrumb, the keyboard and
the path between two nodes. Everything here works the same on `graphos serve`
and on `file://`; apart from the one payload request of a remote-mode
document, none of it sends a request.

> **Large graphs.** Above the embed threshold (`--html-embed-threshold`,
> 32 MiB of estimated payload by default) `--html-mode auto` writes a
> remote-mode `graph.html` with no embedded graph. Opened through
> `graphos serve`, the viewer fetches the graph once from `api/payload` and
> then works as described here. Opened from `file://`, it says to use
> `graphos serve` instead. Above 256 MiB of estimated payload, `graphos serve`
> refuses `api/payload` and the page points to graphos-studio, which loads
> such graphs slice by slice.

The navigation bar and the path panel are emitted hidden: a viewer bundle
older than this navigation shows nothing in their place, and the current one
reveals them.

## Positions

A position is one of:

| Depth | What the canvas shows | Breadcrumb |
|---|---|---|
| Overview | one dot per community | Overview |
| Community | the members of one community | Overview ▸ *community* |
| Community + node | the same, with a node's detail panel open | Overview ▸ *community* ▸ *node* |
| Full | every node | Overview ▸ All nodes (▸ *node*) |
| Custom | the N-hop neighbourhood of a node | Overview ▸ *N-hop neighbourhood of node* |

Clicking a community dot opens that community. Choosing *Community* in the
depth selector with no community selected opens the selected node's
community, or the largest community when no node is selected. Clicking a node, a neighbour in
the detail panel or a search result opens that node's panel; from the
Overview it also opens the node's community. A neighbour in another community
moves the drill-down to that community.

## Address (URL hash)

The viewer writes its position into the fragment of the address on every
change, so the address can be copied, bookmarked or sent:

```text
graph.html#d=community&c=483&n=mod_Auth&h=2&f=ft:1,kind:Module
```

| Key | Value |
|---|---|
| `d` | depth: `overview`, `community`, `full` or `custom` |
| `c` | community id (Community depth) |
| `n` | selected node id, percent-encoded |
| `h` | hop radius of the Custom depth, 1 to 6 |
| `f` | active facets, comma-separated: `ft:<file-type index>`, `kind:<kind>`, `rel:<relation>`, `comm:<community id>`, `bridge:yes` |

Search results are not part of the address. Unknown keys are ignored. When
the facet list would make the fragment longer than 4,096 characters, the
facets are left out and the rest is kept.

Opening a document restores, in this order: the address fragment, then the
position saved for the tab (sessionStorage), then the Overview. A fragment
naming a community or node the graph does not have opens the Overview, with
no error, and the address is rewritten to it. A facet naming a value the graph
does not have (a kind, relation, file type or community) is dropped. A
fragment that does not parse is ignored.

## Back and Forward

Each change of position (depth, community, node) adds one browser history
entry, so the browser's Back and Forward (and Alt+← / Alt+→) step through
positions without leaving the page. Facet toggles and hop changes update the
current entry instead: Back after a few filter changes goes to the previous
position, not to the previous filter.

The ← and → buttons above the canvas do the same as the browser's. Each is
disabled when there is no position in its direction; on a fresh load, Back is
disabled until the first drill-down.

## Breadcrumb

The bar above the canvas shows where you are, up to three segments. Every
segment but the last is a link: clicking it goes to that level (the community
segment closes the node panel), and the step is a history entry like any
other. A community without a label shows its id. A long label is shortened
with an ellipsis; hovering shows it in full.

## Keyboard

| Key | Action |
|---|---|
| `/` | focus the search field (the `/` is not typed) |
| `Esc` | close the help overlay; else clear the text of the focused field; else close the detail panel; else go up one level; at the Overview, clear the search highlight |
| `f` | fit the graph to the viewport |
| `?` | show or hide the list of shortcuts |

The keys other than `Esc` do nothing while the focus is in a text field (the
search, the facet filter, the hop count), so they are typed as usual. Keys
with Ctrl, Alt or Cmd are left to the browser. The renderer's own keys (arrows
to pan, `+` / `-` to zoom) are unchanged. The `?` button at the right of the
breadcrumb bar opens the same list, which is generated from the table that
binds the keys. The list closes on `Esc` or a click outside it.

## Path between two nodes

The detail panel of a node has two buttons, **Path from here** and **Path to
here**. Once both ends are marked, the viewer finds a shortest path between
them over the whole graph, ignoring edge direction and counting hops — the
same rule as `graphos path`. The path's nodes and edges are highlighted and the
rest of the view is dimmed. A path node that the current view does not show
(another community, or hidden by a facet) is drawn for the occasion. The
panel lists the hops (`3 hops: A → B → C → D`).

When the two nodes are not connected, the panel says so and the view is left
as it was; if an earlier path is still drawn, the panel names it ("Still
shown: the path from A to B"). **Clear path** removes the highlight and the drawn extras and
forgets both ends; the position, facets and hop radius are the ones shown
before. Marking ends and clearing the path add no history entry.
