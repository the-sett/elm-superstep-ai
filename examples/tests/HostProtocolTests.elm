module HostProtocolTests exposing (suite)

{-| Tests of the JSON in which `Example.Host` publishes a draft. The Host posts
a `PublishDraft` effect as `Example.Research.codecs` encodes it, and reads the
answer with `Example.Host.eventDecoder`. The compiler checks neither JSON shape,
so a renamed tag or field in the encoding of an effect, or in what
`eventDecoder` reads, still compiles. These tests fail on such a rename.

The fixture is two lists of literal samples. `requestSamples` gives, for each of
the six `Example.Research.Effect` constructors, an effect and the exact JSON text
it is expected to encode to. `responseSamples` gives, for each `Event`
constructor except `EffectFailed`, a JSON text and the event it is expected to
decode to. Both are written out here, not produced by the code under test.

  - Six request tests, one per effect: `Example.Research.codecs.effect.encode`
    of the effect, printed with no indentation, equals the expected text
    character for character, so field order and spacing count. Of the six,
    `Example.Host` sends only `PublishDraft` in this form.
  - Six response tests, one per sample: `eventDecoder` decodes the sample text
    to the expected event.
  - One test: `eventDecoder` fails on an object whose `tag` is `"surprise"`. The
    error message is not checked.

Among what is not tested:

  - An `"effectFailed"` answer, which `eventDecoder` rejects although
    `Example.Research.codecs` writes and reads that tag.
  - A known tag with a missing or mistyped field.
  - Whether `eventDecoder` reads what `Example.Research.codecs` writes for an
    event: the response samples are fixed texts, not encoder output.
  - Decoding an effect with `Example.Research.codecs`.
  - The rest of `Example.Host`: the path, header and status handling of a
    publish, and the chat requests that carry out the other five effects.
  - Any server. Nothing here sends or receives a request.

-}

import Example.Host as Host
import Example.Research as Research exposing (Effect(..), Event(..))
import Expect
import Json.Decode as D
import Json.Encode as E
import Test exposing (Test, describe, test)


{-| All thirteen tests: the request tests, the response tests, and the test of
an unknown tag.
-}
suite : Test
suite =
    describe "Host <-> mock-llm wire protocol"
        [ describe "request bodies (encoded effects)"
            (List.map requestTest requestSamples)
        , describe "response bodies (decoded events)"
            (List.map responseTest responseSamples)
        , test "a response with an unknown tag is rejected" <|
            \_ ->
                D.decodeString Host.eventDecoder """{"tag": "surprise"}"""
                    |> Expect.err
        ]


{-| Builds a test, named `name`, that `Example.Research.codecs.effect.encode`
of `effect`, printed with no indentation, equals `expected` exactly.
-}
requestTest : ( String, Effect, String ) -> Test
requestTest ( name, effect, expected ) =
    test name <|
        \_ ->
            E.encode 0 (Research.codecs.effect.encode effect)
                |> Expect.equal expected


{-| Builds a test, named `name`, that `Example.Host.eventDecoder` decodes `json`
to `expected`.
-}
responseTest : ( String, String, Event ) -> Test
responseTest ( name, json, expected ) =
    test name <|
        \_ ->
            D.decodeString Host.eventDecoder json
                |> Expect.equal (Ok expected)


{-| The request samples, one for each `Example.Research.Effect` constructor: a
test name, the effect, and the JSON text it is expected to encode to: a `tag`
and the payload, if any, in a named field, with no whitespace between tokens.
-}
requestSamples : List ( String, Effect, String )
requestSamples =
    [ ( "requestPlan", RequestPlan "topic X", """{"tag":"requestPlan","request":"topic X"}""" )
    , ( "searchWeb", SearchWebFor "the plan", """{"tag":"searchWeb","plan":"the plan"}""" )
    , ( "searchDocs", SearchDocsFor "the plan", """{"tag":"searchDocs","plan":"the plan"}""" )
    , ( "requestDraft", RequestDraft, """{"tag":"requestDraft"}""" )
    , ( "requestReview", RequestReview "Draft v1", """{"tag":"requestReview","draft":"Draft v1"}""" )
    , ( "publishDraft", PublishDraft "Draft v2", """{"tag":"publishDraft","draft":"Draft v2"}""" )
    ]


{-| The response samples, one for each `Example.Research.Event` constructor
except `EffectFailed`: a test name, a JSON text with the event's `tag` and its
payload in a named field, and the event it is expected to decode to.
-}
responseSamples : List ( String, String, Event )
responseSamples =
    [ ( "planReturned"
      , """{"tag": "planReturned", "plan": "1. gather sources on 'topic X'  2. draft  3. review"}"""
      , PlanReturned "1. gather sources on 'topic X'  2. draft  3. review"
      )
    , ( "webSearchReturned"
      , """{"tag": "webSearchReturned", "findings": ["web: primary source", "web: recent survey"]}"""
      , WebSearchReturned [ "web: primary source", "web: recent survey" ]
      )
    , ( "docSearchReturned"
      , """{"tag": "docSearchReturned", "findings": ["docs: internal design note"]}"""
      , DocSearchReturned [ "docs: internal design note" ]
      )
    , ( "draftReturned"
      , """{"tag": "draftReturned", "draft": "Draft v1: a synthesis of the findings."}"""
      , DraftReturned "Draft v1: a synthesis of the findings."
      )
    , ( "reviewReturned"
      , """{"tag": "reviewReturned", "score": 55}"""
      , ReviewReturned 55
      )
    , ( "publishReturned"
      , """{"tag": "publishReturned", "url": "http://localhost:9000/publications/1"}"""
      , PublishReturned "http://localhost:9000/publications/1"
      )
    ]
