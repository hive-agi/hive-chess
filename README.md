# hive-chess

An IAddon that lets a language model talk about chess positions while a
specialized engine does the calculating. The model asks for analysis, legal
moves and variations through MCP tools, receives lines in Standard Algebraic
Notation with scores, writes annotations, and can put the annotated game in
front of a human in Nibbler.

The model never calculates. An engine (Lc0, Stockfish, any UCI engine)
calculates; the board core decides legality and notation; the model explains.

## Status

Started 2026-12-05. What exists:

- the domain contract, `modules/chess/proto/chess/v1/chess.proto`, and the
  DomainSpec generated from it (`clojure -M:domain gen`, `verify` passes);
- the ports, `src/hive_chess/ports.cljc`.

Everything else in the layout below is planned, not built.

## Method: proto first, correct by construction

The `.proto` is the source of truth. It declares the value types the tool
surface exchanges (Position, Line, Score, Wdl, Analysis, Annotation) and the
UCI engine session as a state machine with invariants:

| law | says |
|---|---|
| `:chess/searching-owes-bestmove`, `:chess/bestmove-owed-only-while-searching` | a search ends in exactly one `bestmove` |
| `:chess/search-needs-position` | `go` is never sent before a `position` |
| `:chess/no-position-before-ready` | nothing but the handshake is sent before `readyok` |

hive-domain compiles that into Malli schemas, test plans, a model for the
model checker and proof obligations. The engine adapter is written against
the machine, and its conformance to the machine is tested, so "sent `go`
while a search was running" is a refused transition instead of a bug to find.

```bash
clojure -M:domain gen      # regenerate the DomainSpec from the proto
clojure -M:domain verify   # rule on the emitted spec
clojure -M:domain check    # regenerate, then fail on git drift
```

`protoc` must be on the PATH for `gen`.

## Layout

| path | host | holds |
|---|---|---|
| `modules/chess/proto` | — | the contract |
| `modules/chess/src-generated` | all | the generated DomainSpec (data) |
| `src/hive_chess/ports.cljc` | all | `IEngine`, `IEngineCatalog`, `IBoardView` |
| `src/hive_chess/board.cljc`, `san.cljc`, `fen.cljc` | all | position, legal moves, notation |
| `src/hive_chess/uci.cljc` | all | UCI codec: render commands, parse `info` and `bestmove` |
| `src/hive_chess/pgn.cljc` | all | annotated game tree to and from PGN |
| `src/hive_chess/tactics.cljc`, `commentary.cljc` | all | threats, exchanges, pins and forks; a comment per move |
| `src/hive_chess/base.cljc`, `themes.cljc`, `survey.cljc` | all | game records, themes of a game, what a set of games shares |
| `src/hive_chess/base/store.clj` | JVM | the game base on disk behind `IGameBase` |
| `src/hive_chess/engine/process.clj` | JVM | a UCI subprocess behind `IEngine` |
| `src/hive_chess/view/nibbler.clj` | JVM | Nibbler behind `IBoardView` and `IEngineCatalog` |
| `src/hive_chess/addon.clj`, `tools.clj` | JVM | the IAddon and its MCP tool |

The portable core is plain Clojure with zero reader conditionals, so it runs
on the JVM, ClojureScript, clojurust and ClojureWasm. Everything
host-specific sits in a boundary namespace behind a port.

## Front ends

Nibbler is the first view. It has no remote-control interface, so the
integration has two parts: hive-chess reads the engine list Nibbler already
keeps (`~/.config/Nibbler/engines.json`: path, weights, backend), and it
shows a position by writing an annotated PGN and opening Nibbler on it.
The engine itself is driven directly over UCI.

Other front ends fit the same ports: the Lichess external-engine API
would put the same engine behind the Lichess analysis board, and a Stockfish
Wasm build would be a second `IEngine`
for the ClojureScript host.

## Status (2026-12-05)

Mounted as the `hive.chess` addon with one tool, `chess`:

| Command | Answer |
|---|---|
| `analyse` | engine lines (SAN, numbered text, eval from White's side, WDL) for `fen` + `moves`; `multipv`, `nodes`, `movetime_ms`, `depth` |
| `position` | FEN, diagram, side to move, legal moves in SAN, check and result |
| `line` | validates SAN or UCI moves; a refusal names the move, the ply and the legal moves |
| `annotate` | marks, comments and variations as PGN |
| `show` | writes the PGN and opens it in Nibbler |
| `engines` | the engines Nibbler knows (`~/.config/Nibbler/engines.json`) |
| `import`, `games`, `explore` | keep a PGN dump in the game base, find games, see what was played from a position |
| `threats` | what each side threatens in a position: mate in one, captures that win material, forks, pins, skewers, promotions |
| `explain` | a comment for every move: what it did, the threats it made, what it left for the other side |
| `themes` | the themes of the base and how many games show each; with `game`, those of one game |
| `study` | the games that show a `theme`, each with the ply to put on the board |
| `survey` | what a set of games has in common against the whole base |

| `session` | a study: a long-lived session on one game, with branches, notes, arrows and a talk with an agent |

### A study: a session on one game that lasts

`session do=open` starts a study of a game (`fen` and `moves`, a base `game`,
or `pgn` with its variations) and answers its id. A study is a file under
`~/.local/share/hive-chess/studies`, so it outlives the process. Its verbs
work the game where the study stands (`hive-chess.game`, `hive-chess.study`):

| `do` | does |
|---|---|
| `state` | the line, the position, the note on the move, where the tree goes on |
| `goto`, `back`, `forward` | stand on another move: `ply` for the mainline, `place` for any move of the tree |
| `play` | play `moves` from there; a move the game does not hold opens a branch |
| `branch` | add a line beside mainline move `at`, with a `comment`, without moving |
| `prune` | remove the branch the study stands in |
| `note` | write on the move: `comment`, `mark`, `arrows` (`from`, `to`, `color`) |
| `threats` | what each side threatens there; `draw` puts the arrows on the move |
| `explain` | comment every mainline move; `draw` adds the arrows of its threats |
| `analyse` | the engine, where the study stands |
| `pgn` | the study as PGN: branches as variations, arrows as `[%cal ...]` |
| `show` | put it on the board, which then follows every change |
| `ask` | put `text` to the agent wired to the host |

A line an explanation plays out is a branch of the game, so the reader steps
through it on the board instead of reading it in a comment.

### The agent-loop seam

hive-chess runs no language model. The agent a study talks to is whatever the
host injects, and the contract is the ACP v1 ports of
[propolis](https://github.com/hive-agi/propolis): an agent is a value that
satisfies `IAcpSessions` (`new-session`) and `IAcpPrompter` (`prompt`), and
hive-chess is its client (`hive-chess.chat`). A study holds one agent session
for as long as it lives; a question is one prompt, carrying where the study
stands; what the agent says comes back as `agent_message_chunk` updates. The
agent works the game through the study's verbs, which are one table offered
twice: as the `session` command, and as an MCP tool catalog behind the
propolis ports (`hive-chess.study/tools`).

On hive-mcp the agent is a ling (`hive-chess.chat.ling`): one headless ling
per turn, each resuming the chat-point run of the turn before, so the ling
remembers the talk. The host's tools are resolved softly, so the addon loads
without a host and `ask` then answers `chess/no-agent`. The ling reaches the
study through the host's `chess` tool, so the hive.chess addon must be mounted
there. Config: `:agent` (another agent), `:ling-agent false` (none),
`:agent-model`, `:agent-tier`, `:agent-presets`, `:agent-turns`.

### The board

The Nibbler fork (branch `chat-arrows`) shows a study: the note of the move on
the board for any line of the tree, arrows, and a chat box. A question typed
there is an event on the control socket (`hive-chess.view.control/listen!`);
`hive-chess.view.events` puts it to the agent about the study on the board,
standing where the window stands, writes the answer into the comment box
while it arrives and shows the study again when the turn ends. With the
`threats` tick on, every position shown gets the arrows of its threats: green
for what the side to move can play, red for what the other side threatens,
yellow for a pin. `:board-events false` turns the listener off.

### A comment and the threats on every move

`explain` comments a whole line, and `show` with `explain: true` puts those
comments on the Nibbler board, one per move, under whatever the model wrote
itself. A comment states facts read off the board
(`hive-chess.tactics`, `hive-chess.commentary`):

```
6. Bc4   Develops the bishop to c4. Threatens mate: Qxf7#. Threatens Bxf7+ (wins the pawn on f7).
11... Nbd7  Develops the knight to d7. Threatens Nxe4 (wins the pawn on e4).
            Pin: the bishop on b5 pins the knight on d7 to the king on e8.
13. Rxd7  Takes the knight on d7, but the rook can be taken there for more: a sacrifice or a mistake.
```

A capture is said to win material when the exchange on its square does (a
static exchange count, pinned pieces left out). A threat is new on the move
that made it and "still there" afterwards. None of this is a judgment: with a
search limit (`nodes`, `movetime_ms` or `depth`) the engine searches every
position, each comment ends with the evaluation, and a move that lost against
the engine's choice gets `?!`, `?` or `??` and that choice as a variation.

### Studying a base

Every game of the base is replayed once for its themes (`hive-chess.themes`),
and what was found is kept in `themes.edn` beside the games:

- tactics: `fork`, `pin`, `skewer`, `discovered-check`, `double-check`;
- `sacrifice` and `queen-sacrifice`: the side that won gave up material that
  was taken;
- mates: `checkmate`, `back-rank-mate`, `smothered-mate`;
- moves: `promotion`, `underpromotion`, `en-passant`, `opposite-castling`;
- endgames: `pawn-endgame`, `rook-endgame`, `queen-endgame`, `bishop-endgame`,
  `opposite-bishops-endgame`, `knight-endgame`, `bishop-vs-knight-endgame`,
  `rook-vs-minor-endgame`, `queen-vs-rook-endgame`.

`study theme=fork` answers the occurrences with their game and `at`, the ply
of the position to solve; `show game=<id> at=<at> explain=true` puts it on the
board. `side`, `won` and the filters of `games` narrow it, and `fen` with
`moves` keep the games that passed through a position by any move order.

`survey` (`hive-chess.survey`) reads a set of games against the whole base:
where the pieces and pawns stand at ply `at` (default 24), the moves played up
to it, castling, themes and results. Each feature carries its share of the set
and of the base; `distinctive` lists the ones at least half again as common in
the set, which is what an opening is known by. Its summary reads like this
(the figures are made up for the example):

```
survey moves=[e4, c5]        White castles queenside: 61% of these games, 14% of the base.
survey theme=sacrifice       Black king on g8: 82% of these games, 55% of the base.
```

The themes are what can be seen on the board, found by geometry and material
without a search; the shares are counts. What they mean is the model's to say.

`hive-chess.pgn/parse` reads PGN back into the same tree `render` takes; a
property test checks that parse of render is the identity.

Test suite: 159 tests, 717 assertions (scripted UCI engine, one live Lc0
test, engine and view doubles). No engine is started at mount; the first
`analyse` starts one and `shutdown!` quits it.

Open: evidence bundle (`clojure -M:domain prove`), the portability run
under ClojureScript and cljw, a remote for this repository.
