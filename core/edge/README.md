# grit.edge

An edge's side of the engine (ADR 0017), over core's traits alone: how an edge serves the tool
requests routed to the places it registers, the instructions it reads at a place, and the one
HTTP listener every edge serving HTTP shares. It is core in the sense of
[`docs/extending.md`](../../docs/extending.md#where-code-goes): what every edge shares and no one
protocol owns, so the Slack and MCP edges, the chat and the kit share it. It depends on core
alone (its Mill `moduleDeps`).

Three packages, `desk`, `http` and `machine`, in that order: `desk` and `http` name each other in
neither direction, and each names core alone, `http` the JDK's HTTP server besides, which nothing
else in grit's main sources imports (STYLE rule 8); `machine` names core and `http`.

## `grit.edge.desk`

What works a `Desk` (ADR 0017): the server that claims and runs the tool requests routed to an
edge's places, one request's run, and what a desk's edge advertises with them: `PlaceFragments`
belongs here as the instructions an edge serving a place advertises with its tools.

- **`Server`**: serves a `Desk`'s requests on a thread of its own, each run by the edge's
  `Tools` (what its tools are where a request was routed) on a virtual thread of its own,
  except that a round's calls of tools that are not read-only share one, run in the reply's
  order, with orphans settled on every pass. What it tells an operator names a request by its slot,
  never by its arguments or its answer.
- **`Run`**: one request run by a `Toolbox`: its arguments read under their repairs, then run
  free or approved as its permit says.
- **`PlaceFragments`**: a place's own instructions as the Place layer of a system prompt, its
  instruction files or the words a deployment declared for it, bounded so a deep tree cannot
  crowd out the rest.

What the code cannot say: an edge holds no transaction and reaches the store only through the
`Desk` and the other traits it is handed (ADR 0002), so anything served here works the same
for an edge in another process. `Server` is lent its `said` per run rather than sharing it with
`Tools`, which separation checking requires; `grit.edge.probes` pins it.

## `grit.edge.http`

An address answered over HTTP: the transport, and nothing carried over it (no MCP, no route, no
credential). An edge hands `Listener.open` a function from a `Request` to an `Answer` and gets a
`Listener` it closes.

- **`Listen`**: a host and port read from text, an IPv6 literal in brackets, and whether it is
  loopback, read from the text alone, so `java.net.InetAddress` stays in `grit.host`.
- **`Request`**, **`Verb`**: a request read whole, its target decoded by `Request.of`, which a
  caller's tests use to build requests as the listener reads them.
- **`Response`**, **`Status`**, **`ContentType`**: what a request is answered with; a status that
  needs a header carries what the header says (`Status.NotAllowed` its verbs).
- **`Answer`**, **`Lines`**: a request answered with a `Response` whole, or held open, 200 and
  text, sending lines while the answer's body runs.
- **`Hosts`**: the names a request's `Host` may give a listener, and the same-origin check of
  its `Origin` and `Sec-Fetch-Site`, which an edge applies before any route, so a page another
  site serves reaches none.
- **`Listener`**: the JDK's `HttpServer` behind the bounds its constants name: each request on a
  virtual thread, a body capped and read within a deadline, and a `close` that returns only once
  no request can still call `answer`.

What the code cannot say: the JDK's server takes the handler that holds `answer` and `log`
untracked, since a Java method's parameter is not capture checked. The proof that this cannot be
observed outside the `Listener`'s capture set sits beside `createContext`; it rests on `close`,
so a listener never closed keeps answering. `answer` is lent `log` per request rather than
holding it, which separation checking requires; `grit.edge.probes` pins it.

## `grit.edge.machine`

This machine's capacities ([`Admissions`](../core/src/host/Admissions.scala), ADR 0072) served to
builds started outside grit: a person's, Claude Code's, another repository's.

- **`MachineListener`**: a loopback `Listener` behind a bearer token, admitting a command to its
  capacity as its checkout's `.grit/requests` names it, and holding its memory and CPU while
  the client's connection stays open; and the machine's standing, naming this deployment's holders.
- **`Client`**: `grit machine admit` and `grit machine capacity`, the bash client (`shell/grit.sh`, built into a constant) every
  repository's `./mill` and `scripts/check` call. It fails open: with no listener answering, or
  an answer it does not know, the command runs unadmitted, saying so.

What the code cannot say: a hold ends when the client's connection does, but the listener learns
that only when a line it sends fails, so a closed client's hold is freed within two beats (`MachineListener.Beat`).

### `MachineListener`'s wire grammar

Every request bears `Authorization: Bearer <token>`, and is refused `401` otherwise.

- `POST /command/machine_admit`, a body `{"v": 1, "dir": "<absolute checkout root>", "argv": ["<program>", "<arg>", …]}`
  (`400` for any other `v` or shape), held open and answered a line at a time: `unrequested` when no
  line of `dir`'s requests begins `argv`; `unavailable <why>` when they or the capacity cannot be
  read; `refused <why>` when it is not admitted to its capacity in time; else `waiting <totals>` each
  beat while it waits, then `admitted <cores>`, then `beat` each beat. Its share is held, for `argv`
  redacted at `dir` on the machine, until a line cannot be sent or the listener closes.
- `GET /command/machine_capacity`: the standing, naming this deployment's holders and every other as
  "another run"; `503` with why when it cannot be read.
