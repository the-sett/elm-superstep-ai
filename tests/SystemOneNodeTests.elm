module SystemOneNodeTests exposing (suite)

{-| These tests run a node built by `Superstep.Ai.systemOneNode` in the engine,
and check the effect it emits, how it reacts to typed answers and to a failed
call, and the classes `Superstep.Ai.classify` gives the errors TypeSafe
answers with.

The graph has one node, `"triage"`, which asks one Noul about a fixed state and
completes by writing the answer to `urgent`. Its effect carries a
`SystemOneRequest`, which holds functions and so cannot be compared with `==`;
the first test compares the request's encoded body and its question keys
instead, through `Ai.SystemOne.spec` and `Ai.SystemOne.keys`.

The answers delivered to the node are produced by `Ai.SystemOne.decoder` from a
response body, so they are exactly what `performSystemOne` would deliver.

Not tested: `performSystemOne` itself, which needs a network; retries;
resumption; routed events.

-}

import Ai.SystemOne as SystemOne
import Ai.Types exposing (Error(..))
import Expect
import Json.Decode as D
import Json.Encode as E
import Superstep exposing (CompiledGraph)
import Superstep.Ai
import Superstep.Channel as Channel
import Superstep.Id exposing (ExecutionId(..), GraphVersion(..))
import Superstep.Node as Node
import Superstep.Runtime as Runtime exposing (ExecutionStatus(..), RuntimeInput(..))
import Test exposing (Test, describe, test)


type alias TState =
    { urgent : Maybe Float }


type TUpdate
    = SetUrgent Float


type TEvent
    = Answered (SystemOne.Answers Float)
    | CallFailed Node.FailureClass String


type TEffect
    = AskJev (Superstep.Ai.SystemOneRequest Float)


channels : Channel.Registry TState TUpdate
channels =
    Channel.custom
        { channelOf = \_ -> "urgent"
        , combine = \channel head tail -> Channel.requireExactlyOne channel head tail
        , apply = \(SetUrgent p) state -> Ok { state | urgent = Just p }
        }


question : SystemOne.Questions Float
question =
    SystemOne.succeed identity
        |> SystemOne.askNamed "urgent" (SystemOne.noul (SystemOne.text "Does this convey urgency?"))


request : Superstep.Ai.SystemOneRequest Float
request =
    { state = SystemOne.text "Help! My payouts have been failing for 3 days."
    , questions = question
    }


config : SystemOne.Config
config =
    { apiKey = "k", model = "jev-latest", baseUrl = Nothing }


graph : Result String (CompiledGraph String TState TUpdate TEvent TEffect)
graph =
    Superstep.empty (GraphVersion 1)
        |> Superstep.withChannels channels
        |> Superstep.addNode "triage"
            (Superstep.Ai.systemOneNode
                { id = "triage"
                , request = \_ -> request
                , toEffect = AskJev
                , fromEvent =
                    \event ->
                        case event of
                            Answered answers ->
                                Just answers

                            _ ->
                                Nothing
                , failure =
                    \event ->
                        case event of
                            CallFailed class reason ->
                                Just (Node.failure class reason)

                            _ ->
                                Nothing
                , onSuccess = \answers _ -> Node.complete [ SetUrgent answers.answers ]
                }
            )
        |> Superstep.startAt "triage"
        |> Superstep.endAt "triage"
        |> Superstep.compileOrError identity
        |> Result.mapError (\fs -> String.join "; " (List.map .message fs))


{-| Starts an execution and returns it with its one pending effect.
-}
started : String -> Result String ( CompiledGraph String TState TUpdate TEvent TEffect, Runtime.Execution String TState TEvent TEffect, Runtime.PendingEffect String TEffect )
started name =
    graph
        |> Result.andThen
            (\g ->
                Runtime.start g (ExecutionId name) { urgent = Nothing }
                    |> Result.mapError Runtime.runtimeErrorToString
                    |> Result.andThen
                        (\r ->
                            case Runtime.pendingEffects r.execution of
                                [ pending ] ->
                                    Ok ( g, r.execution, pending )

                                _ ->
                                    Err "expected exactly one pending effect"
                        )
            )


deliver : TEvent -> String -> Result String ExecutionStatus
deliver event name =
    started name
        |> Result.andThen
            (\( g, execution, pending ) ->
                Runtime.reduce g (ExternalResult { effectId = pending.effectId, event = event }) execution
                    |> Result.mapError Runtime.runtimeErrorToString
                    |> Result.map (\r -> Runtime.status r.execution)
            )


sampleAnswers : Result String (SystemOne.Answers Float)
sampleAnswers =
    D.decodeString (SystemOne.decoder question)
        """{"model":"jev-1.13.0","answers":{"q0_urgent":{"type":"noul","noul":0.95}},"usage":{"input_tokens":296,"output_tokens":20}}"""
        |> Result.mapError D.errorToString


suite : Test
suite =
    describe "Superstep.Ai System One"
        [ test "the node emits the request it was given" <|
            \_ ->
                started "s1"
                    |> Result.map
                        (\( _, _, pending ) ->
                            case pending.payload of
                                AskJev r ->
                                    ( SystemOne.keys r.questions
                                    , E.encode 0 (SystemOne.spec config r.state r.questions).body
                                    )
                        )
                    |> Expect.equal
                        (Ok
                            ( [ "q0_urgent" ]
                            , E.encode 0 (SystemOne.spec config request.state request.questions).body
                            )
                        )
        , test "the node completes on the typed answers" <|
            \_ ->
                sampleAnswers
                    |> Result.andThen
                        (\a ->
                            started "s2"
                                |> Result.andThen
                                    (\( g, execution, pending ) ->
                                        Runtime.reduce g (ExternalResult { effectId = pending.effectId, event = Answered a }) execution
                                            |> Result.mapError Runtime.runtimeErrorToString
                                            |> Result.map (\r -> ( Runtime.status r.execution, (Runtime.currentState r.execution).urgent ))
                                    )
                        )
                    |> Expect.equal (Ok ( Completed, Just 0.95 ))
        , test "a failed call fails the activation" <|
            \_ ->
                deliver (CallFailed Node.Permanent "api error 402: no credit") "s3"
                    |> Expect.equal (Ok (Failed "api error 402: no credit"))
        , describe "classify over TypeSafe's errors"
            [ test "402 is out of credit, and Permanent" <|
                \_ ->
                    SystemOne.apiError 402 "{}"
                        |> Superstep.Ai.classify
                        |> Expect.equal Node.Permanent
            , test "429 is RateLimited" <|
                \_ -> SystemOne.apiError 429 "{}" |> Superstep.Ai.classify |> Expect.equal Node.RateLimited
            , test "529, TypeSafe's overloaded, is Transient" <|
                \_ -> SystemOne.apiError 529 "{}" |> Superstep.Ai.classify |> Expect.equal Node.Transient
            , test "422 is Permanent" <|
                \_ -> SystemOne.apiError 422 "{}" |> Superstep.Ai.classify |> Expect.equal Node.Permanent
            , test "the service's reason carries TypeSafe's parsed message" <|
                \_ ->
                    SystemOne.apiError 529 """{"detail":{"error_type":"overloaded_error","message":"busy"}}"""
                        |> Superstep.Ai.service.describe
                        |> Expect.equal "api error 529: overloaded_error: busy"
            ]
        ]
