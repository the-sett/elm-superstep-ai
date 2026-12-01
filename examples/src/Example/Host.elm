module Example.Host exposing (main, eventDecoder)

{-| A browser application that runs the research workflow of `Example.Research`
in the `elm-superstep` engine, with each effect the workflow's nodes ask for
carried out as a real HTTP call, most of them to a chat model, and every failed
call handed back to the engine with a failure class chosen by
`Superstep.Ai.classify`.

The workflow plans a research request, searches two sources, writes a draft and
has it reviewed, then revises, asks a person for approval or publishes, by the
rules `Example.Research` gives. The workflow, what each node asks for and each
node's retry policy belong to `Example.Research`. This module supplies what
the workflow leaves to its host: the _interpreter_, which is the function
`Superstep.Driver` calls to carry out each effect the engine asks for, and a
view of the run. The driver runs the engine.

Five of the six kinds of effect are chat calls. Each is sent with a fixed system
prompt for its kind, and the text of the reply is parsed into the event the
workflow expects. The call goes through the chat model chosen in the dropdown,
an `Ai.ChatModel.ChatModel`, whose type does not say which provider is behind
it, so the interpreter is the same code whichever is chosen. The dropdown offers
the seven listed in `providerChoices`. The sixth kind, `PublishDraft`, is not a
chat call: `publish` posts the effect itself, as JSON. Every request goes to a
path under `mockServer`.

An interpreter's task cannot fail, so a failure is folded into the workflow's
`EffectFailed` event, which carries a `Superstep.Node.FailureClass` and a
reason. The interpreter chooses the class, not the engine. A failed chat call or
publish gets the class `Superstep.Ai.classify` gives its `Ai.Types.Error`, and a
chat reply that cannot be parsed gets `Permanent`. What the event leads to is
set out under `Example.Research.Event`.

The driver's configuration, and with it the chat model, is built again from the
dropdown for every driver message and every approval. So the dropdown can be
changed during a run, and the chat calls asked for after that go to the new
choice. A run's execution id is made from the provider key chosen when it was
started, and `startRun` says what follows from that.

@docs main, eventDecoder

-}

import Browser
import Example.Research as Research exposing (Effect(..), Event(..), NodeId, Phase(..), State, Update)
import Html exposing (Html, button, div, h1, h2, input, li, option, p, pre, select, strong, text, ul)
import Html.Attributes as Attr
import Html.Events as Events
import Http
import Json.Decode as D
import Json.Encode as E
import Superstep.Driver as Driver
import Superstep exposing (CompiledGraph)
import Superstep.Id as Id exposing (ExecutionId(..), InterruptId)
import Ai.ChatModel as Api exposing (ChatModel)
import Ai.Mock as Mock
import Ai.Providers as Providers
import Ai.Types as Types
import Superstep.Node as Node
import Superstep.Ai as Ai
import Superstep.Runtime as Runtime
    exposing
        ( Execution
        , ExecutionStatus(..)
        , InterruptState
        , ScheduledEffect
        )
import Superstep.Trace as Trace
import Task exposing (Task)


{-| The base URL of the endpoint every request this application makes is sent
to. Each chat model in `providerChoices` is reached at a path under it, and
`publish` posts to its `/interpret` path.
-}
mockServer : String
mockServer =
    "http://localhost:9000"


{-| The chat models the dropdown offers, each under its _provider key_, which is
the dropdown's value and label for it and part of the execution id of a run
started with it.

Each is reached at its own path under `mockServer`. `mock` is an `Ai.Mock` chat
model and sends no key. `openai`, `anthropic`, `google_genai` and `cohere` are
built by their `Ai.Providers` constructors with the base URL overridden and the
key `"test-key"`. `bedrock_converse` and `ibm` take their URL as a required
field; `ibm` also takes a placeholder token and project, and `bedrock_converse`
takes no credential.

-}
providerChoices : List ( String, ChatModel )
providerChoices =
    [ ( "mock"
      , Mock.chatModel { baseUrl = mockServer, apiKey = Nothing, model = "mock-llm-1" }
      )
    , ( "openai"
      , Providers.openAi
            { apiKey = "test-key", model = "gpt-test", baseUrl = Just (mockServer ++ "/openai/v1") }
      )
    , ( "anthropic"
      , Providers.anthropic
            { apiKey = "test-key", model = "claude-test", baseUrl = Just (mockServer ++ "/anthropic") }
      )
    , ( "google_genai"
      , Providers.googleGenAi
            { apiKey = "test-key", model = "gemini-test", baseUrl = Just (mockServer ++ "/gemini") }
      )
    , ( "bedrock_converse"
      , Providers.bedrockConverse
            { gatewayUrl = mockServer ++ "/bedrock", model = "test.converse-model" }
      )
    , ( "cohere"
      , Providers.cohere
            { apiKey = "test-key", model = "command-test", baseUrl = Just (mockServer ++ "/cohere") }
      )
    , ( "ibm"
      , Providers.ibm
            { baseUrl = mockServer ++ "/watsonx"
            , accessToken = "test-token"
            , projectId = "test-project"
            , model = "granite-test"
            , version = Nothing
            }
      )
    ]


{-| The application: the page defined by `init`, `update` and `view`, with no
subscriptions.
-}
main : Program () Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.none
        }



-- MODEL ----------------------------------------------------------------------


{-| Everything the page holds between messages: what the controls are set to,
and the run, if one has been started.

`request` is the research request in the text box, which the next `Start`
begins with. `driver` is `Nothing` until a `Start` succeeds, and each later one
that succeeds replaces it. `notice` is the reason the most recent `Start`
failed, and is `Nothing` if it succeeded or there has been none.

-}
type alias Model =
    { request : String
    , providerKey : String
    , driver : Maybe (Driver.Driver NodeId State Event Effect)
    , notice : Maybe String
    }


{-| Returns the page as it opens: a sample research request, the `mock` chat
model chosen, and no run.
-}
init : () -> ( Model, Cmd Msg )
init _ =
    ( { request = "Write a short report on pure graph runtimes"
      , providerKey = "mock"
      , driver = Nothing
      , notice = Nothing
      }
    , Cmd.none
    )


{-| Returns the chat model listed under `model.providerKey` in
`providerChoices`, or, for a key not listed there, the same mock chat model as
the `mock` entry.
-}
selectedChatModel : Model -> ChatModel
selectedChatModel model =
    providerChoices
        |> List.filter (\( key, _ ) -> key == model.providerKey)
        |> List.head
        |> Maybe.map Tuple.second
        |> Maybe.withDefault
            (Mock.chatModel { baseUrl = mockServer, apiKey = Nothing, model = "mock-llm-1" })



-- UPDATE ---------------------------------------------------------------------


{-| Everything that can happen to the page: something the user did, or a
message from the driver's own commands.

`RequestEdited` carries the whole new text of the research request.

`ProviderChosen` carries the provider key chosen in the dropdown. A run already
started sends the chat calls it asks for after this to the new chat model.

`StartClicked` asks for a new run with the current request and chat model.

`GotDriverMsg` carries the result of an effect or the firing of a timer. It is
handed to the current run's driver even when it answers an effect of a run that
has since been replaced.

`ApprovalClicked` carries the interrupt being answered and the decision, `True`
for Approve and `False` for Reject.

-}
type Msg
    = RequestEdited String
    | ProviderChosen String
    | StartClicked
    | GotDriverMsg (Driver.Msg Event)
    | ApprovalClicked InterruptId Bool


{-| Builds the driver configuration that runs `graph` with each effect carried
out by `interpret`, the chat calls through `chatModel`.
-}
config : ChatModel -> CompiledGraph NodeId State Update Event Effect -> Driver.Config NodeId State Update Event Effect Msg
config chatModel graph =
    { graph = graph
    , interpret = interpret chatModel
    , toMsg = GotDriverMsg
    }


{-| Returns the page after `msg`, with the commands the driver asks for.

A driver message goes to the current run's driver, and an approval resumes the
interrupt it names with a JSON boolean. Both are ignored when there is no run.

-}
update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        RequestEdited request ->
            ( { model | request = request }, Cmd.none )

        ProviderChosen key ->
            ( { model | providerKey = key }, Cmd.none )

        StartClicked ->
            startRun model

        GotDriverMsg driverMsg ->
            withDriver model (\cfg driver -> Driver.update cfg driverMsg driver)

        ApprovalClicked interruptId decision ->
            withDriver model
                (\cfg driver -> Driver.resume cfg interruptId (E.bool decision) driver)


{-| Starts a run of the workflow on `model.request` with the chat model now
chosen, and makes it the run the page shows. If the workflow does not compile
or the engine rejects the start, the reason becomes the notice and the page
keeps the run it had.

The execution id is `"host-demo-"` followed by the provider key, so runs started
with the same key share an execution id, and effects at the same place in the
two runs get the same effect id. Results of the previous run's effects still
arrive after a new start, and go to the new run's driver. One whose effect id is
not among the new run's pending effects is ignored as stale, but one whose id
matches can be taken as the new run's result. Under a different key the effect
ids differ.

-}
startRun : Model -> ( Model, Cmd Msg )
startRun model =
    case Research.compiledGraph of
        Err findings ->
            ( { model
                | notice =
                    Just ("graph did not compile: " ++ String.join "; " (List.map .message findings))
              }
            , Cmd.none
            )

        Ok graph ->
            let
                cfg =
                    config (selectedChatModel model) graph

                executionId =
                    ExecutionId ("host-demo-" ++ model.providerKey)
            in
            case Driver.start cfg executionId (Research.initialState model.request) of
                Err err ->
                    ( { model | notice = Just (Runtime.runtimeErrorToString err) }, Cmd.none )

                Ok ( driver, cmd ) ->
                    ( { model | driver = Just driver, notice = Nothing }, cmd )


{-| Applies `step` to the current run's driver and returns the page holding the
driver it gives back, or the page unchanged when there is no run.

`step` is given a driver configuration built afresh from the chat model now
chosen in the dropdown. So changing the dropdown during a run sends the chat
calls asked for after that to the new chat model, while the execution id stays
the one the run was started with.

-}
withDriver :
    Model
    ->
        (Driver.Config NodeId State Update Event Effect Msg
         -> Driver.Driver NodeId State Event Effect
         -> ( Driver.Driver NodeId State Event Effect, Cmd Msg )
        )
    -> ( Model, Cmd Msg )
withDriver model step =
    case ( Research.compiledGraph, model.driver ) of
        ( Ok graph, Just driver ) ->
            step (config (selectedChatModel model) graph) driver
                |> Tuple.mapFirst (\next -> { model | driver = Just next })

        _ ->
            ( model, Cmd.none )



-- THE EFFECT INTERPRETER -----------------------------------------------------


{-| Returns the task that carries out one scheduled effect and gives its outcome
as a workflow event.

The five chat effects are sent through `chatModel` by `chat`, each with its own
system prompt. The replies to the two searches are split into findings by
`lines`, and the reply to the review is read as a score by `parseScore`; the
plan and the draft are the whole reply. `RequestDraft` carries nothing, so the
draft is asked for with the fixed message "Write the draft now." and none of the
findings. `PublishDraft` is carried out by `publish`, whichever chat model is
chosen.

-}
interpret : ChatModel -> ScheduledEffect NodeId Effect -> Task Never Event
interpret chatModel scheduled =
    case scheduled.effect of
        RequestPlan request ->
            chat chatModel scheduled plannerPrompt request (PlanReturned >> Ok)

        SearchWebFor plan ->
            chat chatModel scheduled webSearchPrompt plan (lines >> WebSearchReturned >> Ok)

        SearchDocsFor plan ->
            chat chatModel scheduled docSearchPrompt plan (lines >> DocSearchReturned >> Ok)

        RequestDraft ->
            chat chatModel scheduled writerPrompt "Write the draft now." (DraftReturned >> Ok)

        RequestReview draft ->
            chat chatModel scheduled reviewerPrompt draft parseScore

        PublishDraft _ ->
            publish scheduled


{-| Returns the task that sends one chat request to `chatModel`, with `system`
as its system prompt and `content` as its one user message, and turns the text
of the reply into an event with `parse`.

The request asks for at most 512 tokens and carries the scheduled effect's
`idempotencyKey`. A failed call becomes `EffectFailed` with the class
`Superstep.Ai.classify` gives its error and `Ai.Types.errorToString` of the
error as the reason. A reply that `parse` rejects is not a failed call and does
not go through `classify`: it becomes `EffectFailed` with the class
`Superstep.Node.Permanent` and `parse`'s message as the reason.

-}
chat :
    ChatModel
    -> ScheduledEffect NodeId Effect
    -> String
    -> String
    -> (String -> Result String Event)
    -> Task Never Event
chat chatModel scheduled system content parse =
    Api.call
        { system = system
        , messages = [ { role = Types.User, content = content } ]
        , maxTokens = 512
        , temperature = Nothing
        , stopSequences = []
        , idempotencyKey = Just scheduled.idempotencyKey
        }
        chatModel
        |> Task.map
            (\response ->
                case parse response.content of
                    Ok event ->
                        event

                    Err reason ->
                        EffectFailed Node.Permanent reason
            )
        |> Task.onError
            (\error -> Task.succeed (EffectFailed (Ai.classify error) (Types.errorToString error)))


{-| Returns the task that carries out a `PublishDraft` effect by posting it to
the `/interpret` path under `mockServer`, encoded as `Example.Research.codecs`
encodes an effect, with the scheduled effect's `idempotencyKey` in an
`Idempotency-Key` header and a timeout of 30 seconds.

The answer is read by `resolvePublish`, and is delivered as whichever event
`eventDecoder` reads from it, which need not be `PublishReturned`. A failure
becomes `EffectFailed` with the class `Superstep.Ai.classify` gives it and
`Ai.Types.errorToString` of it as the reason, as in `chat`.

-}
publish : ScheduledEffect NodeId Effect -> Task Never Event
publish scheduled =
    Http.task
        { method = "POST"
        , headers = [ Http.header "Idempotency-Key" scheduled.idempotencyKey ]
        , url = mockServer ++ "/interpret"
        , body = Http.jsonBody (Research.codecs.effect.encode scheduled.effect)
        , resolver = Http.stringResolver resolvePublish
        , timeout = Just 30000
        }
        |> Task.onError
            (\error -> Task.succeed (EffectFailed (Ai.classify error) (Types.errorToString error)))


{-| Reads the answer to a publish request as an event, or as the
`Ai.Types.Error` it amounts to.

A body with a success status must be one `eventDecoder` accepts, and one it
rejects becomes a `Transport` error holding `Http.BadBody`. Any other status
becomes an `ApiError` carrying the status and the raw body. It never becomes an
`OutOfCredit` error, so `Ai.Types.kind` judges it by its status alone.

-}
resolvePublish : Http.Response String -> Result Types.Error Event
resolvePublish response =
    case response of
        Http.BadUrl_ url ->
            Err (Types.Transport (Http.BadUrl url))

        Http.Timeout_ ->
            Err (Types.Transport Http.Timeout)

        Http.NetworkError_ ->
            Err (Types.Transport Http.NetworkError)

        Http.BadStatus_ metadata body ->
            Err (Types.ApiError { status = metadata.statusCode, message = body })

        Http.GoodStatus_ _ body ->
            D.decodeString eventDecoder body
                |> Result.mapError (D.errorToString >> Http.BadBody >> Types.Transport)


{-| A decoder for the answer to a publish request: a JSON object whose `tag`
names one of the six events that report an effect's result, with that event's
payload in named fields, as `Example.Research.codecs` writes them. Any other tag
fails, `"effectFailed"` included, although `Example.Research.codecs` reads it.
-}
eventDecoder : D.Decoder Event
eventDecoder =
    D.field "tag" D.string
        |> D.andThen
            (\tag ->
                case tag of
                    "planReturned" ->
                        D.map PlanReturned (D.field "plan" D.string)

                    "webSearchReturned" ->
                        D.map WebSearchReturned (D.field "findings" (D.list D.string))

                    "docSearchReturned" ->
                        D.map DocSearchReturned (D.field "findings" (D.list D.string))

                    "draftReturned" ->
                        D.map DraftReturned (D.field "draft" D.string)

                    "reviewReturned" ->
                        D.map ReviewReturned (D.field "score" D.int)

                    "publishReturned" ->
                        D.map PublishReturned (D.field "url" D.string)

                    other ->
                        D.fail ("unknown event: " ++ other)
            )


{-| Reads the reply to a review as `ReviewReturned` with its score. The reply,
trimmed of surrounding whitespace, must read as an integer, and any integer is
accepted, although `reviewerPrompt` asks for one from 0 to 100. Any other reply
gives an error that quotes it.
-}
parseScore : String -> Result String Event
parseScore content =
    String.toInt (String.trim content)
        |> Maybe.map ReviewReturned
        |> Result.fromMaybe ("unparseable review score: " ++ content)


{-| Returns the lines of `content` that are not blank, each trimmed of
surrounding whitespace.
-}
lines : String -> List String
lines content =
    String.lines content
        |> List.map String.trim
        |> List.filter (not << String.isEmpty)



-- SYSTEM PROMPTS -------------------------------------------------------------


{-| The system prompt for `RequestPlan`, whose user message is the research
request. The whole reply is taken as the plan.
-}
plannerPrompt : String
plannerPrompt =
    "You are a research planner. Reply with a concise numbered plan for the request."


{-| The system prompt for `SearchWebFor`, whose user message is the plan. The
reply is read as one finding per line.
-}
webSearchPrompt : String
webSearchPrompt =
    "You are a web search engine. Reply with one finding per line."


{-| The system prompt for `SearchDocsFor`, whose user message is the plan. The
reply is read as one finding per line.
-}
docSearchPrompt : String
docSearchPrompt =
    "You are a document search engine. Reply with one finding per line."


{-| The system prompt for `RequestDraft`. It asks for a draft synthesising the
findings, but no findings are sent: the user message is the fixed text "Write
the draft now." The whole reply is taken as the draft.
-}
writerPrompt : String
writerPrompt =
    "You are a writer. Write a draft synthesising the findings."


{-| The system prompt for `RequestReview`, whose user message is the draft. The
reply is read as the score by `parseScore`.
-}
reviewerPrompt : String
reviewerPrompt =
    "You are a reviewer. Reply with a single integer quality score between 0 and 100."



-- VIEW -----------------------------------------------------------------------


{-| Renders the page: a heading, a line naming the chat model now chosen, the
notice if there is one, the controls, and the current run if one has started.
-}
view : Model -> Html Msg
view model =
    div
        [ Attr.style "font-family" "sans-serif"
        , Attr.style "max-width" "48rem"
        , Attr.style "margin" "2rem auto"
        , Attr.style "padding" "0 1rem"
        ]
        [ h1 [] [ text "Compute-graph host — research workflow" ]
        , p []
            [ text
                ("Effects run through a sealed ChatModel against the mock LLM endpoint; "
                    ++ "results feed back into the pure engine. Currently using: "
                    ++ Api.toString (selectedChatModel model)
                    ++ "."
                )
            ]
        , viewNotice model.notice
        , viewControls model
        , case model.driver of
            Nothing ->
                text ""

            Just driver ->
                viewRun driver
        ]


{-| Renders `notice` in red, or nothing when it is `Nothing`.
-}
viewNotice : Maybe String -> Html Msg
viewNotice notice =
    case notice of
        Nothing ->
            text ""

        Just message ->
            p [ Attr.style "color" "#b00020" ] [ text message ]


{-| Renders the text box for the research request, the dropdown of provider
keys with the current one selected, and the Start button.
-}
viewControls : Model -> Html Msg
viewControls model =
    div
        [ Attr.style "display" "flex"
        , Attr.style "gap" "0.5rem"
        , Attr.style "margin-bottom" "1rem"
        ]
        [ input
            [ Attr.value model.request
            , Events.onInput RequestEdited
            , Attr.style "flex" "1"
            ]
            []
        , select [ Events.onInput ProviderChosen, Attr.id "provider" ]
            (List.map
                (\( key, _ ) ->
                    option
                        [ Attr.value key, Attr.selected (key == model.providerKey) ]
                        [ text key ]
                )
                providerChoices
            )
        , button [ Events.onClick StartClicked ] [ text "Start" ]
        ]


{-| Renders a run: its status, the error with which the engine rejected the
most recent input if it did, its state, its pending effects, the interrupts
waiting for an answer, and the trace.
-}
viewRun : Driver.Driver NodeId State Event Effect -> Html Msg
viewRun driver =
    let
        exec =
            Driver.execution driver
    in
    div []
        [ h2 [] [ text ("Status: " ++ statusToString (Runtime.status exec)) ]
        , viewNotice (Maybe.map Runtime.runtimeErrorToString (Driver.lastError driver))
        , viewState (Runtime.currentState exec)
        , viewPending exec
        , viewInterrupts exec
        , viewLog (List.map (Trace.formatEvent Research.nodeKey) (Driver.trace driver))
        ]


{-| Renders `state` as a list of labelled values: the phase always, and the
plan, findings, draft, review score, count of drafts, approval and publication
once each is set. The findings are left out while there are none, and the count
of drafts while it is zero. The research request is not shown.
-}
viewState : State -> Html Msg
viewState state =
    ul []
        (List.filterMap identity
            [ Just (field "Phase" (phaseToString state.phase))
            , Maybe.map (field "Plan") state.plan
            , if List.isEmpty state.findings then
                Nothing

              else
                Just (field "Findings" (String.join " · " state.findings))
            , Maybe.map (field "Draft") state.draft
            , Maybe.map (\score -> field "Review score" (String.fromInt score)) state.review
            , if state.drafts == 0 then
                Nothing

              else
                Just (field "Drafts written" (String.fromInt state.drafts))
            , Maybe.map
                (\approved ->
                    field "Approved"
                        (if approved then
                            "yes"

                         else
                            "no"
                        )
                )
                state.approved
            , Maybe.map (field "Published at") state.publication
            ]
        )


{-| Renders one labelled value as a list item.
-}
field : String -> String -> Html Msg
field label value =
    li [] [ strong [] [ text (label ++ ": ") ], text value ]


{-| Renders the run's pending effects, each with its attempt number and effect
id, or nothing when there are none.
-}
viewPending : Execution NodeId State Event Effect -> Html Msg
viewPending exec =
    case Runtime.pendingEffects exec of
        [] ->
            text ""

        pending ->
            div []
                [ h2 [] [ text "In flight" ]
                , ul []
                    (List.map
                        (\p ->
                            li []
                                [ text
                                    (describeEffect p.payload
                                        ++ " (attempt "
                                        ++ String.fromInt p.attempt
                                        ++ ", "
                                        ++ Id.effectIdToString p.effectId
                                        ++ ")"
                                    )
                                ]
                        )
                        pending
                    )
                ]


{-| Renders a panel for each active interrupt, or nothing when there are none.
-}
viewInterrupts : Execution NodeId State Event Effect -> Html Msg
viewInterrupts exec =
    case Runtime.activeInterrupts exec of
        [] ->
            text ""

        interrupts ->
            div [] (List.map viewInterrupt interrupts)


{-| Renders the approval panel for one interrupt: its payload, read as a
string, and Approve and Reject buttons that answer it `True` or `False`. The
panel is the same whatever the interrupt's kind, and a payload that is not a
JSON string is shown as "(unreadable payload)".
-}
viewInterrupt : InterruptState NodeId -> Html Msg
viewInterrupt istate =
    let
        draft =
            D.decodeValue D.string istate.interrupt.payload
                |> Result.withDefault "(unreadable payload)"
    in
    div
        [ Attr.style "border" "1px solid #ccc"
        , Attr.style "padding" "1rem"
        , Attr.style "margin" "1rem 0"
        ]
        [ h2 [] [ text "Approval required" ]
        , p [] [ text draft ]
        , button [ Events.onClick (ApprovalClicked istate.interruptId True) ] [ text "Approve" ]
        , button
            [ Events.onClick (ApprovalClicked istate.interruptId False)
            , Attr.style "margin-left" "0.5rem"
            ]
            [ text "Reject" ]
        ]


{-| Renders `log` as the trace, one entry per line.
-}
viewLog : List String -> Html Msg
viewLog log =
    div []
        [ h2 [] [ text "Trace" ]
        , pre
            [ Attr.style "background" "#f5f5f5"
            , Attr.style "padding" "1rem"
            , Attr.style "overflow-x" "auto"
            ]
            [ text (String.join "\n" log) ]
        ]



-- FORMATTING HELPERS ---------------------------------------------------------


{-| Returns a short description of an effect for the list of pending effects.
Only the plan's includes its payload, the research request.
-}
describeEffect : Effect -> String
describeEffect effect =
    case effect of
        RequestPlan request ->
            "plan '" ++ request ++ "'"

        SearchWebFor _ ->
            "search the web"

        SearchDocsFor _ ->
            "search documents"

        RequestDraft ->
            "write a draft"

        RequestReview _ ->
            "review the draft"

        PublishDraft _ ->
            "publish the draft"


{-| Returns the words the page shows for an execution status. A `Failed` status
includes its reason.
-}
statusToString : ExecutionStatus -> String
statusToString execStatus =
    case execStatus of
        Ready ->
            "ready"

        RunningSuperstep ->
            "running"

        WaitingForEffects ->
            "waiting for effects"

        Listening ->
            "listening"

        Interrupted ->
            "awaiting human input"

        Completed ->
            "completed"

        Failed reason ->
            "failed: " ++ reason

        Cancelled ->
            "cancelled"


{-| Returns the words the page shows for a phase of the workflow. `Reviewing`
includes its round, shown as the number of the draft under review.
-}
phaseToString : Phase -> String
phaseToString phase =
    case phase of
        New ->
            "new"

        Planning ->
            "planning"

        Drafting ->
            "drafting"

        Reviewing round ->
            "reviewing draft " ++ String.fromInt round

        AwaitingHuman ->
            "awaiting approval"

        Publishing ->
            "publishing"

        Done ->
            "done"

        Rejected ->
            "rejected"
