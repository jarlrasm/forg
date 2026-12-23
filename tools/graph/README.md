# Effect graph viewer

A forg app for the browser that shows the effect graph of a run: the calls in a list, and for the call you pick a
timeline (one row per node, a bar from when its dependencies were done to when it was done) or the layers of the graph
(each node one layer after its deepest dependency). Both draw an arrow from each node to the nodes that wait for it.

Write the graph of a run as JSON:

```bash
forg run src/Main.forg --dump-graph=graph.json
```

Build the viewer and serve it, since a browser does not load wasm from a `file://` page:

```bash
forg build tools/graph/Viewer.forg --target browser -I lib -o out/graph
```

```bash
python3 -m http.server 8000 --directory out/graph
```

Open http://localhost:8000 and paste the contents of `graph.json` into the field.

`forgc graph src/Main.forg --json` gives the same JSON without running the program (no times, so the timeline shows
no bars, but the layers do).
