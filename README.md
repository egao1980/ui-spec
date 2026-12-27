# ui-spec

Checked models of the [ui-protocol](https://github.com/egao1980/ui-protocol) run, its views, their outbox and the wire between them (slice UM of the cl-stack UI roadmap, [cl-stack#1105](https://github.com/egao1980/cl-stack/issues/1105)).

Contract: [docs/capabilities/ui.md, "UM contract"](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md#um-contract).

## What the model covers

`ui-spec:ui-run-model` is one `defspec` (spec-protocol): a CLOS protocol and a Quint module (`UiRun`, instance `UiRunTest`). It models the UD contract of ui-protocol 0.4.0 on a tree of one node, one handler and at most one request:

- commits, and the four ways the program commits (another prop, the handler's prop, a remount, a request);
- views and their links: `:connected`, `:away`, `:detached`;
- frames: the ops or the whole tree for a view that returns, by the run's commit history;
- a view's events: the outbox while away, the results, the default event rules (`:gone`, `:stale`), at most once delivery, resends;
- giving a view up: a close, the away timeout, and the cancel form when no view is left;
- a given-up id that attaches again: the contract (`reattach-view`) and ui-protocol 0.4.0 as built (`reattach-fresh`).

Seven invariants (`ui-spec:*invariants*`) are checked by Quint. The model is of the contract, not of the code: where ui-protocol leaves the contract, a replay diverges and the divergence is filed on ui-protocol. The brief has the full table and the decisions.

`ui-spec.views:ui-views-model` (module `UiViews`) has several views on one run, each with its own part of the tree: mirrors per view class, a frame per view for each commit, who hears a reported value (`:echo`), views of a subtree, a reader that is refused (`:denied`), and the end frame. Three views, one of them a reader; at most six commits. Eight invariants.

`ui-spec.wire-model:ui-wire-model` (module `UiWire`) has the messages of [ui-wire](https://github.com/egao1980/ui-wire) in flight between a run and one view: acknowledgements, a frame's `from` and `seen`, a gap answered by `resync`, a broken channel, and the return to a new run. Three events, six commits, two runs. Its invariants say, among other things: no event is applied twice, also when the run forgets results or is another run, and no frame has the value of a secret field.

`ui-spec.drops:ui-drops-model` (module `UiDrops`) has drops: who may drop what where. Two cards that can be dragged and a bin that takes them and can be dragged itself; a view of everything that may drop on the desk only, a view of the desk that may drop anywhere, the display, and an agent. A drop names its source, and the run judges it when it lands, by the source as it is then: also a drop that waited, after a remount, after the bin went where the view may not drop or does not see it, and when it names a node of another view. Four drops, six commits, a history of two. Nine invariants.

It models what ui-protocol does, also where the contract is open or silent:

- A drop that names no source is applied where the program has no rule about drops, and refused `:drop-source` where it has one. Whether it should be refused everywhere is [ui-protocol#112](https://github.com/egao1980/ui-protocol/issues/112). Until then a view gets the bin dropped on itself by leaving the source out: `not-on-itself` holds for drops that name it.
- A card that is switched off can be dropped where no rule of the program refuses it.
- A handle that a view guessed while it was away, of a node that came meanwhile and that its next frame shows, is not told from one it knows.

The last three have `*faults*` (a rule to break, and the invariant that catches it, by the init action `faulty-init`) and `*scenarios*` (what a trace must be able to reach).

What the checks prove: a simulation looks at some thousands of random runs, so it finds faults and proves nothing about the runs it did not take. The bounded check with Apalache covers every run up to its number of steps, and no longer one.

| Bounded check | Steps | Result |
|---------------|-------|--------|
| `UiRunTest`, all invariants | 3 | holds (in the suite) |
| `UiViewsTest`, all invariants | 2 | holds; about 18 minutes, so not in the suite |
| `UiWireTest` | none | simulation only |
| `UiDropsTest`, all invariants | 4 | holds; about 4 minutes, so not in the suite |

## Systems

| System | Package | Holds |
|--------|---------|-------|
| `ui-spec` | `ui-spec`, `ui-spec.views`, `ui-spec.wire-model`, `ui-spec.drops` | the models; depends on spec-protocol only |
| `ui-spec/headless` | `ui-spec.headless` | the replay drivers for the models of one image: runs, views, drops; depends on ui-protocol 0.23.0, `ui-protocol/headless` and policy-protocol |
| `ui-spec/wire` | `ui-spec.wire` | the replay drivers over ui-wire 0.11.0 |
| `ui-spec/tests` | `ui-spec/tests` | the Rove suites and the frozen fixtures |

## The driver

`ui-spec.headless:headless-driver` is a `spec-protocol.mbt:mbt-driver`. It replays a trace of the model against a headless ui-protocol run of its own small program and against scripted views (`stack-ui-headless:headless-view`), using only what ui-protocol and spec-protocol export.

```lisp
(let ((driver (ui-spec.headless:make-headless-driver)))   ; &key commit-history away-timeout
  (unwind-protect
       (spec-protocol.mbt:replay-trace driver trace)      ; => final sut, :ok or :aborted
    (ui-spec.headless:driver-stop driver)))
```

- `(driver-run driver)` is the headless run of the current replay, `(driver-view driver id)` the scripted view first attached under `id`; both are NIL without a replay.
- A difference between the model and ui-protocol is a `spec-protocol:spec-conformance-divergence` (restarts `continue` and `abort-trace`). After each action the driver also compares the tree of every scripted view that is on the run's commit with the run's tree; a difference there is a divergence on the variable `tree`.
- An action the driver does not know is a `spec-protocol:spec-error`.
- Call everything on one thread: a headless run belongs to the thread that made it.

What a trace does to a view goes through generic functions: `driver-attach`, `driver-drop`, `driver-return`, `driver-close`, `driver-fire`, `driver-resend`, `driver-settle`, and to read it `driver-view-commit`, `driver-view-tree`, `driver-view-frames`, `driver-view-outbox`, `driver-view-results`. A subclass of `headless-driver` that has its own replays the same traces against another kind of view.

- `ui-spec.headless:make-views-driver` replays `ui-views-model`. Keys: `:commit-history`, `:audience-rules`, `:view-access`.
- `ui-spec.wire:make-wire-driver` replays `ui-run-model` with a channel between the run and each view. One step has no meaning there: a view without a link that sends an event again. It ends the replay with `ui-spec.wire:not-on-the-wire`.
- `ui-spec.headless:make-drops-driver` replays `ui-drops-model`, and `ui-spec.wire:make-wire-drops-driver` the same traces with a channel between the run and each view. Keys: `:commit-history`, `:view-access`, `:drop-rules`. A view behind a channel cannot name a node it does not show: such a step ends the replay with `not-on-the-wire`.
- `ui-spec.wire:make-message-driver` replays `ui-wire-model`. Each end reads when the trace says so, and what is in flight is compared message by message. Keys: `:commit-history`, `:secret`.
- `ui-spec.wire:make-hose` makes the two ends of its channel: a `wire-channel` in one image that can hold messages back and lose them.

## Running the checks

```lisp
(asdf:test-system "ui-spec")
```

or `cl-repo test` in the checkout. The frozen traces and the golden `tests/fixtures/ui-run.qnt` need neither Node nor Java, so this is what CI runs.

| Suite | Needs | Checks |
|-------|-------|--------|
| `model-test` | nothing | the UD examples, the guards and the invariants on the CLOS projection; the frozen traces on the CLOS driver |
| `quint-test` | nothing for the golden file; quint for the typecheck, the runs, the simulations and the scenarios; quint and a JDK (`JAVA_HOME`: 21 or later for quint 0.35, 17 before it) for the bounded check with Apalache. On Windows that check needs quint 0.35 | the Quint side of the model |
| `headless-test` | nothing for the frozen traces; quint for the fresh simulations | the driver, and ui-protocol against the traces |
| `views-test` | the same | `ui-views-model`, its faults, and ui-protocol against its traces |
| `wire-test` | the same | the traces of `ui-run-model` over ui-wire; `ui-wire-model`, its faults, and ui-wire against its traces |
| `drops-test` | the same | `ui-drops-model`, its faults, and ui-protocol and ui-wire against its traces |

Tests that need a tool that is not there are skipped. quint is found through `QUINT_BIN` or on `PATH`.

`headless-test` accepts exactly two outcomes for a given-up id that attaches again, and requires one of them: ui-protocol refuses the id (the `link-reattach` traces conform, the `asbuilt` ones diverge at `reattachFresh`), or it attaches it again (the `link-reattach` traces diverge at `reattachView` on `link`, the `asbuilt` ones conform; ui-protocol 0.4.0, [ui-protocol#18](https://github.com/egao1980/ui-protocol/issues/18)).

## Regenerating the fixtures

The fixtures in `tests/fixtures` are written by `freeze-fixtures` (in `tests/quint-test.lisp`), never by hand. It needs quint:

```lisp
(asdf:load-system "ui-spec/tests")
(in-package #:ui-spec/tests)
(use-quint-backend)
(freeze-fixtures)
```

It rewrites the golden files from the models (`freeze-run-fixtures`, `freeze-views-fixtures`, `freeze-wire-fixtures` and `freeze-drops-fixtures` do one model each), deletes every `*.itf.json` whose name does not start with `regression-`, and freezes new traces from fixed seeds: `link-step-0..5` (the default step, all invariants), up to three `link-reattach-*` (traces of `reattachStep` that take `reattachView`), one `scenario-<name>-0` per entry of `ui-spec:*scenarios*`, and one `asbuilt-<invariant>-0` per invariant the as-built step violates. For the other models: `views-step`, `views-away`, `wire-step`, `wire-away`, `drops-step`, `drops-away` (random runs), a `-scenario-<name>` and a `-fault-<name>` trace per entry of their lists. `wire-unheard` is kept as it is: a view that returns and never acknowledged a frame ([ui-wire#29](https://github.com/egao1980/ui-wire/issues/29)); ui-wire before 0.11.0 does not follow it. Run the checks afterwards: a change of the model changes the traces, and the replay against ui-protocol has to be looked at again.

## License

MIT.
