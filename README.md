# elm-superstep-ai

This package lets a node in an `elm-superstep` graph call a chat model from
`elm-ai`, and lets the engine's retry policies act on the ways that call fails.
Neither of those packages depends on the other; this one depends on both, and
consists of one module, `Superstep.Ai`.

```
elm-superstep   elm-ai
      ▲           ▲
      └─────┬─────┘
     elm-superstep-ai
```

## What it provides

A model call is split in two, as `Superstep.Service` in `elm-superstep`
describes: it is performed by the application's interpreter, and awaited by a
node in the graph. `Superstep.Ai` has something for each half.

- `classify` turns an `elm-ai` error into the failure class the engine's retry
  policies test.
- `service` is `elm-ai` as a `Superstep.Service.Service`: `classify` for the
  class, and `Ai.Types.errorToString` for the reason.
- `perform` is for the interpreter. It sends one request to a `ChatModel` and
  folds the reply, or the converted failure, into the application's own event
  type.
- `chatNode` and `structuredOutputNode` build the node that awaits the call.
  They return ordinary `Superstep.Node.Node` values, built with
  `Superstep.Service.callNode`. `structuredOutputNode` also decodes the reply's
  text as JSON before the node reacts to it.
- `performSystemOne` and `systemOneNode` do the same for a System One model,
  TypeSafe's Jev, asked typed questions through `Ai.SystemOne` rather than
  sent a chat request. The node reacts to the answers already read into the
  caller's type, and its failures are classified by the same `classify`.

## How failures are classified

`classify` reads the error's `Ai.Types.kind` and gives:

- `RateLimited` for `RateLimited`;
- `Timeout` for `Timeout`;
- `Transient` for `Transient`;
- `Permanent` for `QuotaExhausted`;
- `Permanent` for `Invalid`.

An exhausted credit balance is `Permanent` because retrying cannot help until
someone adds credit. Whether a `Permanent` failure is retried is the retry
policy's decision; `Superstep.Node.retryTransient` does not retry it.

Once converted, an empty balance is not reliably told apart from a request
the provider rejected: both are `Permanent`, and the reason is written in the
same form for both, the status and the error's message. Code that must treat
them differently reads `Ai.Types.kind` of the `Ai.Types.Error` in the
interpreter, before the error is converted, and so does not use `perform` for
that call. A node built by this package cannot pause on such a failure: its
failure it recognises can only fail the activation, and it does not support
resumption.

## Using it

The node and the interpreter share the application's event type. Here both
outcomes of a call are folded into one event, `ModelAnswered`:

```elm
type Event
    = ModelAnswered (Result NodeFailure Ai.Types.Response)

type Effect
    = CallModel Ai.Types.Request

draftNode : Node NodeId State Update Event Effect
draftNode =
    Superstep.Ai.chatNode
        { id = Draft
        , request =
            \ctx ->
                { system = "You write short product descriptions."
                , messages = [ { role = Ai.Types.User, content = ctx.state.brief } ]
                , maxTokens = 400
                , temperature = Nothing
                , stopSequences = []
                , idempotencyKey = Nothing
                }
        , toEffect = CallModel
        , fromEvent =
            \event ->
                case event of
                    ModelAnswered (Ok response) ->
                        Just response

                    ModelAnswered (Err _) ->
                        Nothing
        , failure =
            \event ->
                case event of
                    ModelAnswered (Err nodeFailure) ->
                        Just nodeFailure

                    ModelAnswered (Ok _) ->
                        Nothing
        , onResponse = \response _ -> Superstep.Node.complete [ SetDraft response.content ]
        }
        |> Superstep.Node.withRetry (Superstep.Node.retryTransient 3)

interpret : ChatModel -> ScheduledEffect NodeId Effect -> Task Never Event
interpret model scheduled =
    case scheduled.effect of
        CallModel request ->
            Superstep.Ai.perform ModelAnswered
                { request | idempotencyKey = Just scheduled.idempotencyKey }
                model
```

The example depends on two things:

- A built node has no retry policy. Without the `withRetry` line, a failed call
  fails the activation and is not retried.
- `perform` hands the request to the model unchanged. The engine's idempotency
  key for the effect reaches the provider only because the interpreter copies
  it into the request.

The module documentation for `Superstep.Ai` gives the rest: how the node treats
events it does not recognise, when it completes, and how a structured reply is
decoded.

## Develop

`elm.json` is an **application** with `../elm-superstep/src` and
`../elm-ai/src` as source directories until both are published, because a
package `elm.json` cannot name source directories. On publication it becomes a
package that depends on the two by name.

Tooling is pnpm, pinned in `package.json` (`packageManager`), so
`corepack pnpm …` works without a global install. The one dependency allowed to
run an install script is `elm`, which fetches its binary
(`pnpm.onlyBuiltDependencies`). `elm` and `elm-test` are pinned exactly: their
prerelease-style versions (`0.19.1-6`, `0.19.1-revision12`) resolve differently
under a caret across pnpm releases.

Elm cannot document an application, so elm-doc-preview builds a package from
it, taking the name, summary and `exposed-modules` from `elm-application.json`.
Because the two sibling packages are source directories, their modules appear
in the preview beside `Superstep.Ai`.

```bash
pnpm install
pnpm check      # ./check.sh: Superstep.Ai and the examples
pnpm test       # ./test.sh: classification and the node builders, then the
                # JSON the Host publishes a draft in
pnpm preview    # elm-doc-preview on http://localhost:8000, live-reloading
                # (pnpm preview --no-browser --port 8123 to pass flags)
```

`examples/` holds `Example.Host`, a browser application that runs
`elm-superstep`'s `Example.Research` workflow through a chat model chosen from
a dropdown. There are seven, all sent to `elm-ai`'s `mock-llm-server.py`:
`Ai.Mock`'s own format, and six providers' wire protocols. Its interpreter
classifies failed calls with `classify`, and the workflow's retry policies
decide what is retried.

```bash
cd examples
./host.sh                   # build, then serve http://localhost:8080 with the
                            # mock LLM server on :9000
FAIL_FIRST=1 ./host.sh      # the mock server fails the first delivery of
                            # each effect it has not failed before; the
                            # interpreter classifies each failure Transient,
                            # and the nodes' retry policies retry it
node e2e-host.js            # with host.sh running: headless Chromium (at
                            # /usr/bin/chromium) runs the workflow to
                            # publication with each of the seven chat models
EXPECT_RETRIES=1 node e2e-host.js   # against a freshly started FAIL_FIRST=1
                                    # server: also checks that the trace shows
                                    # the simulated outage and a second attempt
```
