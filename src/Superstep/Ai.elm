module Superstep.Ai exposing
    ( classify, service, perform
    , ChatConfig, chatNode
    , StructuredConfig, structuredOutputNode
    , SystemOneRequest, performSystemOne
    , SystemOneConfig, systemOneNode
    )

{-| This module lets a node in an `elm-superstep` graph call a chat model from
`elm-ai`, and lets the engine's retry policies act on the ways that call fails.
Neither package depends on the other; this module depends on both.

A failed model call gives an `Ai.Types.Error`, which says what went wrong, and
`Ai.Types.kind` derives from it an `Ai.Types.ErrorKind`, which says what the
caller can do about it. The engine reads neither. What it acts on is a
`Superstep.Node.NodeFailure`: a `Superstep.Node.FailureClass` and a reason for
people to read. A node's retry policy tests the class, with the number of
attempts made, to decide whether a failed instance of the node runs again.
Which class each error kind becomes is decided by `classify`. The rest of the
module carries requests out, and outcomes back, through the application's own
effect and event types.

A call is split in two, as `Superstep.Service` describes. It is _performed_ in
the application's interpreter, the function that carries out each effect the
engine hands to the application, and `service` and `perform` are for that
half. It is _awaited_ in the graph, by a node that recognises the outcome, such
as one built with `chatNode` or `structuredOutputNode`.


# Failures and effects

@docs classify, service, perform


# Nodes

The builders return ordinary `Superstep.Node.Node` values, built with
`Superstep.Service.callNode`, and the engine treats them like any other node.
Because the effect and event types are the application's, a builder is given
three functions to cross between them and `elm-ai`'s types: `toEffect` wraps an
`Ai.Types.Request` in the effect type, `fromEvent` picks an `Ai.Types.Response`
out of an event, and `failure` picks out a _folded failure_, a failed call
that the interpreter has expressed as an event because its task cannot fail.

A built node has no retry policy, so a failed call is not retried unless one is
added to it with `Superstep.Node.withRetry`.

Here the interpreter folds both outcomes into one event, `ModelAnswered`, by
handing it to `perform`, and the node picks each outcome back out of it.
`Draft`, `SetDraft` and the `brief` field of the state belong to the
application.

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

@docs ChatConfig, chatNode
@docs StructuredConfig, structuredOutputNode


# System One nodes

A System One model, such as TypeSafe's Jev, is asked typed questions through
`Ai.SystemOne` rather than sent a chat request, so it has a node and a perform
function of its own. They work as `chatNode` and `perform` do, with one
difference: the answers arrive already read into the caller's type, because
the `Ai.SystemOne.Questions` value carries its own decoder. A response that
does not fit that type fails the call inside `Ai.SystemOne`, as
`Transport (Http.BadBody …)`, which `classify` makes `Permanent`: the same
class `structuredOutputNode` gives an undecodable reply.

Its failures are `Ai.Types.Error`s, so `classify` and `service` apply to them
unchanged. An empty TypeSafe balance, status 402, is `QuotaExhausted`, and so
`Permanent` here like any other; an application that must pause on it rather
than fail reads `Ai.Types.kind` before converting, as for a chat call.

@docs SystemOneRequest, performSystemOne
@docs SystemOneConfig, systemOneNode

-}

import Ai.ChatModel as ChatModel exposing (ChatModel)
import Ai.SystemOne as SystemOne
import Ai.Types as Types exposing (ErrorKind(..))
import Json.Decode as D
import Superstep.Node as Node exposing (Node, NodeContext, NodeFailure, NodeReaction)
import Superstep.Service as Service
import Task exposing (Task)


{-| Returns the failure class for `error`, chosen by its `Ai.Types.kind`:

  - `RateLimited` becomes `RateLimited`;
  - `Timeout` becomes `Timeout`;
  - `Transient` becomes `Transient`;
  - `QuotaExhausted` becomes `Permanent`;
  - `Invalid` becomes `Permanent`.

`CancelledFailure` is never returned. Which kind an error has is decided by
`Ai.Types.kind`, and what each class means to a retry policy is set out under
`Superstep.Node.FailureClass`.

`QuotaExhausted` is `Permanent` because, as `Ai.Types.ErrorKind` says, retrying
cannot help until a person adds credit. Since `Invalid` is `Permanent` too, the
class does not tell an empty credit balance from a request the provider
rejected. Code that must treat the two differently reads `Ai.Types.kind` of the
`Ai.Types.Error` itself, before it is converted.

-}
classify : Types.Error -> Node.FailureClass
classify error =
    case Types.kind error of
        RateLimited ->
            Node.RateLimited

        Timeout ->
            Node.Timeout

        Transient ->
            Node.Transient

        QuotaExhausted ->
            Node.Permanent

        Invalid ->
            Node.Permanent


{-| The `Superstep.Service.Service` for `elm-ai` errors: `classify` chooses the
class, and `Ai.Types.errorToString` gives the reason.

The reason is written the same way for an `ApiError` and an `OutOfCredit`
error, as the status and the error's `message`. So neither the class nor the
reason of a failure converted by this service reliably tells an empty credit
balance from a request the provider rejected.

-}
service : Service.Service Types.Error
service =
    { classify = classify
    , describe = Types.errorToString
    }


{-| Returns a task that sends `request` to `model` and succeeds with the event
`toEvent` builds: `toEvent (Ok response)` for a reply, and `toEvent (Err f)` for
a failed call, where `f` is the error converted by `service`.

The task cannot fail, so it has the result type an interpreter must have, as
`Superstep.Service.perform` describes. `perform` hands `request` to
`Ai.ChatModel.call` unchanged. The idempotency key the engine gives each
effect, the `idempotencyKey` of a `Superstep.Runtime.ScheduledEffect`, is sent
only if the interpreter copies it into the request's own `idempotencyKey`
field.

-}
perform : (Result NodeFailure Types.Response -> event) -> Types.Request -> ChatModel -> Task Never event
perform toEvent request model =
    ChatModel.call request model
        |> Service.perform service toEvent


{-| Everything a chat node needs to know about its one model call: how to build
the request, how to carry it out and back through the application's effect and
event types, and how to react to the reply.

`request` is called each time the node is activated, a retry included.

`fromEvent` is tried first, so an event that both it and `failure` accept is
taken as a reply. An event that neither accepts is ignored and the node stays
active, even if that event carried the node's failed call. Both are also
applied to routed events, as `Superstep.Service.CallConfig` describes, and
neither can tell which request an event answers.

`onResponse` gives the node's reaction to a reply. The node completes only if
that reaction completes it, as one from `Superstep.Node.complete` does. If it
leaves the node active, `onResponse` is called again for each later event that
`fromEvent` accepts.

-}
type alias ChatConfig nodeId state update event effect =
    { id : nodeId
    , request : NodeContext nodeId state -> Types.Request
    , toEffect : Types.Request -> effect
    , fromEvent : event -> Maybe Types.Response
    , failure : event -> Maybe Node.NodeFailure
    , onResponse : Types.Response -> NodeContext nodeId state -> NodeReaction nodeId update event effect
    }


{-| Builds a node that, when activated, emits `toEffect (request ctx)` and then
reacts to the outcome: to a reply with the reaction `onResponse` returns, and to
a failed call by failing the activation with the `NodeFailure` that `failure`
picked out.

The node is a `Superstep.Service.callNode`, whose docstring gives the rest of
its behaviour. It has no retry policy, so a failed call is not retried unless a
policy is added to the returned node with `Superstep.Node.withRetry`. For
example, `Superstep.Node.retryTransient` retries the classes `classify` gives to
rate limits, timeouts and transient errors, and not `Permanent`.

The node does not support resumption. If `onResponse` suspends it, resuming
it fails it with class `Permanent` and the reason "node does not support
resume", as `Superstep.Task.node` describes.

-}
chatNode : ChatConfig nodeId state update event effect -> Node nodeId state update event effect
chatNode config =
    Service.callNode
        { id = config.id
        , request = config.request
        , toEffect = config.toEffect
        , fromEvent =
            \event ->
                case config.fromEvent event of
                    Just response ->
                        Just (Ok response)

                    Nothing ->
                        Maybe.map Err (config.failure event)
        , onResponse = config.onResponse
        }


{-| Everything a structured-output node needs: the same as a `ChatConfig`,
except that the reply is decoded before the node reacts to it.

`decoder` is applied to the reply's text, and `onSuccess` gives the node's
reaction to the decoded value, in place of `onResponse`.

-}
type alias StructuredConfig nodeId state update event effect a =
    { id : nodeId
    , request : NodeContext nodeId state -> Types.Request
    , toEffect : Types.Request -> effect
    , fromEvent : event -> Maybe Types.Response
    , failure : event -> Maybe Node.NodeFailure
    , decoder : D.Decoder a
    , onSuccess : a -> NodeContext nodeId state -> NodeReaction nodeId update event effect
    }


{-| Builds a chat node whose reply must be a JSON document that `decoder`
accepts, and which reacts to the decoded value with `onSuccess`.

The node emits the request as `request` builds it, and adds nothing to ask the
model for JSON. The whole of the reply's `content` is decoded as it stands,
so any text around the JSON other than whitespace, such as a Markdown code
fence, makes it undecodable. The reply's `finishReason` is not consulted, so a
reply cut short at `maxTokens` is decoded like any other.

A reply that does not decode fails the activation with class `Permanent` and
the reason `"undecodable structured output: "` followed by the decode error, as
`Json.Decode.errorToString` gives it. Whether that failure is retried is the
retry policy's decision; `Superstep.Node.retryTransient` does not retry it.

A failed call never reaches the decoder, and everything else, the lack of a
retry policy included, is as for `chatNode`.

-}
structuredOutputNode : StructuredConfig nodeId state update event effect a -> Node nodeId state update event effect
structuredOutputNode config =
    chatNode
        { id = config.id
        , request = config.request
        , toEffect = config.toEffect
        , fromEvent = config.fromEvent
        , failure = config.failure
        , onResponse =
            \response ctx ->
                case D.decodeString config.decoder response.content of
                    Ok value ->
                        config.onSuccess value ctx

                    Err err ->
                        Node.failWith
                            (Node.failure Node.Permanent
                                ("undecodable structured output: " ++ D.errorToString err)
                            )
        }


{-| What one System One call asks: the state, and the questions about it,
whose answers are read into `a`.

A `Questions` value holds functions, so neither it nor an effect carrying it
can be encoded. An application that persists its pending effects, to resume
after a crash, encodes instead whatever it builds the request from, such as
the state and a name for the question set, and rebuilds the request when it
decodes the effect.

-}
type alias SystemOneRequest a =
    { state : SystemOne.Content
    , questions : SystemOne.Questions a
    }


{-| Returns a task that asks `request` of the System One model `config`
describes, and succeeds with the event `toEvent` builds: `toEvent (Ok answers)`
for the answers, and `toEvent (Err f)` for a failed call, where `f` is the
error converted by `service`.

The task cannot fail, so it has the result type an interpreter must have.

-}
performSystemOne :
    (Result NodeFailure (SystemOne.Answers a) -> event)
    -> SystemOne.Config
    -> SystemOneRequest a
    -> Task Never event
performSystemOne toEvent config request =
    SystemOne.call config request.state request.questions
        |> Service.perform service toEvent


{-| Everything a System One node needs: the same as a `ChatConfig`, with a
`SystemOneRequest` in place of the chat request and the typed answers in place
of the chat reply.

`onSuccess` gives the node's reaction to the answers. The rules for
`fromEvent` and `failure` are those of `ChatConfig`.

-}
type alias SystemOneConfig nodeId state update event effect a =
    { id : nodeId
    , request : NodeContext nodeId state -> SystemOneRequest a
    , toEffect : SystemOneRequest a -> effect
    , fromEvent : event -> Maybe (SystemOne.Answers a)
    , failure : event -> Maybe Node.NodeFailure
    , onSuccess : SystemOne.Answers a -> NodeContext nodeId state -> NodeReaction nodeId update event effect
    }


{-| Builds a node that, when activated, emits `toEffect (request ctx)` and then
reacts to the outcome: to the answers with the reaction `onSuccess` returns,
and to a failed call by failing the activation with the `NodeFailure` that
`failure` picked out.

Like `chatNode`, it is a `Superstep.Service.callNode`, it has no retry policy
until one is added with `Superstep.Node.withRetry`, and it does not support
resumption.

-}
systemOneNode : SystemOneConfig nodeId state update event effect a -> Node nodeId state update event effect
systemOneNode config =
    Service.callNode
        { id = config.id
        , request = config.request
        , toEffect = config.toEffect
        , fromEvent =
            \event ->
                case config.fromEvent event of
                    Just answers ->
                        Just (Ok answers)

                    Nothing ->
                        Maybe.map Err (config.failure event)
        , onResponse = config.onSuccess
        }
