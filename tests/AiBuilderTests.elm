module AiBuilderTests exposing (suite)

{-| These tests run nodes built by `Superstep.Ai.chatNode` and
`Superstep.Ai.structuredOutputNode` in the engine, and check the effect a chat
node emits and how each builder's node reacts to a few answering events.

Each test compiles a graph with a single node, which is both where the graph
starts and where it ends. The node's request is `baseRequest` whatever its
context, and its effect is `LlmCall` carrying that request. Each run starts an
execution from a state in which `answer` and `score` are both `Nothing`, then
delivers one event as the result of the one pending effect: `ModelReturned`
carrying a reply, or `CallFailed` carrying a class and a reason. The third test
makes two runs; the others make one.

The tests check that:

  - for the `chatNode` in `chatGraph`, the pending effects after the start
    are exactly one `LlmCall baseRequest`, and after a reply whose text is
    `"42"` the status is `Completed` and `answer` is `Just "42"`;
  - for the same node, after `CallFailed Node.Permanent "outage"` the status is
    `Failed "outage"`;
  - for a `structuredOutputNode` whose decoder reads an `Int` from the field
    `score`, and whose `failure` accepts no event, a reply whose text is
    `{"score": 87}` gives the status `Completed` with `score` equal to
    `Just 87`, and a reply whose text is `not json at all` gives a `Failed`
    status whose reason contains `"undecodable structured output"`.

Among what is not tested:

  - the failure class in the second and third tests, since a `Failed` status
    carries only a reason;
  - the effect a structured-output node emits: the third test accepts any
    single pending effect;
  - any retry: the built nodes have no retry policy, and none is added;
  - an event that neither `fromEvent` nor `failure` accepts, or that both
    accept;
  - routed events;
  - an `onResponse` or `onSuccess` that does not complete the node;
  - resumption;
  - a node that is the source of a join;
  - `Superstep.Ai.perform` and `Superstep.Ai.service`.

-}

import Expect
import Superstep exposing (CompiledGraph)
import Superstep.Channel as Channel
import Superstep.Id exposing (ExecutionId(..), GraphVersion(..))
import Superstep.Ai
import Ai.Types as Types
import Superstep.Node as Node
import Superstep.Runtime as Runtime exposing (ExecutionStatus(..), RuntimeInput(..))
import Json.Decode as D
import Test exposing (Test, describe, test)


{-| The state the test graphs write to: the chat node's answer and the
structured-output node's decoded score.
-}
type alias BState =
    { answer : Maybe String, score : Maybe Int }


{-| A write to one field of `BState`. `SetAnswer` sets `answer`, and `SetScore`
sets `score`.
-}
type BUpdate
    = SetAnswer String
    | SetScore Int


{-| The outcome of a node's model call, as the tests deliver it.

`ModelReturned` carries a reply.

`CallFailed` is a failed call expressed as an event, carrying the class and
reason of the failure. `chatGraph`'s `failure` turns it into a
`Superstep.Node.NodeFailure`.

-}
type BEvent
    = ModelReturned Types.Response
    | CallFailed Node.FailureClass String


{-| The effect the test nodes request: a model call, carrying its request.
-}
type BEffect
    = LlmCall Types.Request


{-| The channel registry for `BState`. Each update is on a channel named for the
field it sets, and `Channel.requireExactlyOne` refuses more than one write to a
channel in the same commit.
-}
channels : Channel.Registry BState BUpdate
channels =
    Channel.custom
        { channelOf =
            \u ->
                case u of
                    SetAnswer _ ->
                        "answer"

                    SetScore _ ->
                        "score"
        , combine = \channel head tail -> Channel.requireExactlyOne channel head tail
        , apply =
            \u state ->
                Ok <|
                    case u of
                        SetAnswer a ->
                            { state | answer = Just a }

                        SetScore n ->
                            { state | score = Just n }
        }


{-| The request every test node builds, whatever its context.
-}
baseRequest : Types.Request
baseRequest =
    { system = "You are helpful."
    , messages = [ { role = Types.User, content = "hi" } ]
    , maxTokens = 64
    , temperature = Nothing
    , stopSequences = []
    , idempotencyKey = Nothing
    }


{-| Returns a reply whose text is `content`, with the same fixed values in every
other field.
-}
response : String -> Types.Response
response content =
    { content = content
    , model = "test-model"
    , usage = { inputTokens = 1, outputTokens = 1, cachedInputTokens = 0 }
    , finishReason = Types.Stop
    }


{-| The graph for the first two tests, or the messages of its compile findings
joined with `"; "`.

Its one node, `"ask"`, is a `chatNode` that takes `ModelReturned` as a reply and
`CallFailed` as a failure, and completes on a reply by writing the reply's text
to `answer`.

-}
chatGraph : Result String (CompiledGraph String BState BUpdate BEvent BEffect)
chatGraph =
    Superstep.empty (GraphVersion 1)
        |> Superstep.withChannels channels
        |> Superstep.addNode "ask"
            (Superstep.Ai.chatNode
                { id = "ask"
                , request = \_ -> baseRequest
                , toEffect = LlmCall
                , fromEvent =
                    \event ->
                        case event of
                            ModelReturned r ->
                                Just r

                            _ ->
                                Nothing
                , failure =
                    \event ->
                        case event of
                            CallFailed class reason ->
                                Just (Node.failure class reason)

                            _ ->
                                Nothing
                , onResponse = \r _ -> Node.complete [ SetAnswer r.content ]
                }
            )
        |> Superstep.startAt "ask"
        |> Superstep.endAt "ask"
        |> Superstep.compileOrError identity
        |> Result.mapError (\fs -> String.join "; " (List.map .message fs))


{-| The three tests of the node builders described above.
-}
suite : Test
suite =
    describe "Superstep.Ai node builders"
        [ test "chatNode is an ordinary node: it emits the injected effect and completes on the response" <|
            \_ ->
                chatGraph
                    |> Result.andThen
                        (\graph ->
                            Runtime.start graph (ExecutionId "b") { answer = Nothing, score = Nothing }
                                |> Result.mapError Runtime.runtimeErrorToString
                                |> Result.andThen
                                    (\r ->
                                        case List.map .payload (Runtime.pendingEffects r.execution) of
                                            [ LlmCall req ] ->
                                                if req == baseRequest then
                                                    case Runtime.pendingEffects r.execution of
                                                        [ pending ] ->
                                                            Runtime.reduce graph
                                                                (ExternalResult { effectId = pending.effectId, event = ModelReturned (response "42") })
                                                                r.execution
                                                                |> Result.mapError Runtime.runtimeErrorToString

                                                        _ ->
                                                            Err "unreachable"

                                                else
                                                    Err "the injected request was not emitted verbatim"

                                            _ ->
                                                Err "expected exactly the injected LlmCall effect"
                                    )
                        )
                    |> Result.map
                        (\r ->
                            ( Runtime.status r.execution, (Runtime.currentState r.execution).answer )
                        )
                    |> Expect.equal (Ok ( Completed, Just "42" ))
        , test "a recognised failure event fails the activation (feeding the retry machinery)" <|
            \_ ->
                chatGraph
                    |> Result.andThen
                        (\graph ->
                            Runtime.start graph (ExecutionId "b2") { answer = Nothing, score = Nothing }
                                |> Result.mapError Runtime.runtimeErrorToString
                                |> Result.andThen
                                    (\r ->
                                        case Runtime.pendingEffects r.execution of
                                            [ pending ] ->
                                                Runtime.reduce graph
                                                    (ExternalResult { effectId = pending.effectId, event = CallFailed Node.Permanent "outage" })
                                                    r.execution
                                                    |> Result.mapError Runtime.runtimeErrorToString

                                            _ ->
                                                Err "expected one pending effect"
                                    )
                        )
                    |> Result.map (\r -> Runtime.status r.execution)
                    |> Expect.equal (Ok (Failed "outage"))
        , test "structuredOutputNode decodes the completion and rejects garbage as Permanent" <|
            \_ ->
                let
                    graphFor =
                        Superstep.empty (GraphVersion 1)
                            |> Superstep.withChannels channels
                            |> Superstep.addNode "extract"
                                (Superstep.Ai.structuredOutputNode
                                    { id = "extract"
                                    , request = \_ -> baseRequest
                                    , toEffect = LlmCall
                                    , fromEvent =
                                        \event ->
                                            case event of
                                                ModelReturned r ->
                                                    Just r

                                                _ ->
                                                    Nothing
                                    , failure = \_ -> Nothing
                                    , decoder = D.field "score" D.int
                                    , onSuccess = \score _ -> Node.complete [ SetScore score ]
                                    }
                                )
                            |> Superstep.startAt "extract"
                            |> Superstep.endAt "extract"
                            |> Superstep.compileOrError identity
                            |> Result.mapError (\fs -> String.join "; " (List.map .message fs))

                    runWith content =
                        graphFor
                            |> Result.andThen
                                (\graph ->
                                    Runtime.start graph (ExecutionId "b3") { answer = Nothing, score = Nothing }
                                        |> Result.mapError Runtime.runtimeErrorToString
                                        |> Result.andThen
                                            (\r ->
                                                case Runtime.pendingEffects r.execution of
                                                    [ pending ] ->
                                                        Runtime.reduce graph
                                                            (ExternalResult { effectId = pending.effectId, event = ModelReturned (response content) })
                                                            r.execution
                                                            |> Result.mapError Runtime.runtimeErrorToString

                                                    _ ->
                                                        Err "expected one pending effect"
                                            )
                                )
                in
                Expect.all
                    [ \_ ->
                        runWith """{"score": 87}"""
                            |> Result.map (\r -> ( Runtime.status r.execution, (Runtime.currentState r.execution).score ))
                            |> Expect.equal (Ok ( Completed, Just 87 ))
                    , \_ ->
                        runWith "not json at all"
                            |> Result.map (\r -> Runtime.status r.execution)
                            |> Result.map isPermanentFailure
                            |> Expect.equal (Ok True)
                    ]
                    ()
        ]


{-| Returns whether `s` is `Failed` with a reason that contains
`"undecodable structured output"`. It does not see the failure class, which a
`Failed` status does not carry.
-}
isPermanentFailure : ExecutionStatus -> Bool
isPermanentFailure s =
    case s of
        Failed reason ->
            String.contains "undecodable structured output" reason

        _ ->
            False
