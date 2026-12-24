# ui-spec

A checked model of the [ui-protocol](https://github.com/egao1980/ui-protocol) run, its views and their outbox (slice UM of the cl-stack UI roadmap, [cl-stack#1105](https://github.com/egao1980/cl-stack/issues/1105)).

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

## Systems

| System | Package | Holds |
|--------|---------|-------|
| `ui-spec` | `ui-spec` | the model; depends on spec-protocol only |
| `ui-spec/headless` | `ui-spec.headless` | the replay driver; depends on ui-protocol 0.4.0 and `ui-protocol/headless` |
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

## Running the checks

```lisp
(asdf:test-system "ui-spec")
```

or `cl-repo test` in the checkout. The frozen traces and the golden `tests/fixtures/ui-run.qnt` need neither Node nor Java, so this is what CI runs.

| Suite | Needs | Checks |
|-------|-------|--------|
| `model-test` | nothing | the UD examples, the guards and the invariants on the CLOS projection; the frozen traces on the CLOS driver |
| `quint-test` | nothing for the golden file; quint for the typecheck, the runs, the simulations and the scenarios; quint and a JDK 17 or later (`JAVA_HOME`) for the bounded check with Apalache | the Quint side of the model |
| `headless-test` | nothing for the frozen traces; quint for the fresh simulations | the driver, and ui-protocol against the traces |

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

It rewrites the golden `ui-run.qnt` from the model, deletes every `*.itf.json` whose name does not start with `regression-`, and freezes new traces from fixed seeds: `link-step-0..5` (the default step, all invariants), up to three `link-reattach-*` (traces of `reattachStep` that take `reattachView`), one `scenario-<name>-0` per entry of `ui-spec:*scenarios*`, and one `asbuilt-<invariant>-0` per invariant the as-built step violates. Run the checks afterwards: a change of the model changes the traces, and the replay against ui-protocol has to be looked at again.

## License

MIT.
