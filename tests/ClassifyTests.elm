module ClassifyTests exposing (suite)

{-| As `Superstep.Ai` describes, a retry policy tests a failure's class, with
the number of attempts made, to decide whether a failed instance runs again.
So a change in the class `Superstep.Ai.classify` gives an `elm-ai` error can
change what is retried. These tests fix that class for a few errors, so that
such a change does not go unnoticed.

There is no graph. Each test builds `Ai.Types.Error` values directly and
compares the result with a `Superstep.Node.FailureClass`, or, in the last test,
with a `Superstep.Node.NodeFailure`. Every `ApiError` and `OutOfCredit` has an
empty message, except the last test's.

The tests check that:

  - an `ApiError` with status 429 is `RateLimited`;
  - an `OutOfCredit` with status 429 is `Permanent`;
  - an `ApiError` with status 409, 500 or 503 is `Transient`;
  - `Transport Http.NetworkError` is `Transient`;
  - `Transport Http.Timeout`, and an `ApiError` with status 408, are
    `Timeout`;
  - an `ApiError` with status 400, and `Transport (Http.BadBody "x")`, are
    `Permanent`;
  - `Superstep.Service.failure Superstep.Ai.service` turns an `ApiError` with
    status 503 and message `"overloaded"` into a failure equal to
    `Node.failure Node.Transient "api error 503: overloaded"`.

Among what is not tested:

  - `Transport (Http.BadUrl _)` and `Transport (Http.BadStatus _)`;
  - an `ApiError` with any other status, such as 401, 403 or 404;
  - an `OutOfCredit` with any status other than 429;
  - the reason `Superstep.Ai.service` gives for any other error;
  - `Superstep.Ai.perform`;
  - whether any class is retried, which is the retry policy's decision.

-}

import Ai.Types exposing (Error(..))
import Expect
import Http
import Superstep.Ai as Ai
import Superstep.Node as Node
import Superstep.Service as Service
import Test exposing (Test, describe, test)


{-| The seven tests of `Superstep.Ai.classify` and `Superstep.Ai.service`
described above.
-}
suite : Test
suite =
    describe "Superstep.Ai.classify"
        [ test "a rate limit is RateLimited" <|
            \_ -> Ai.classify (ApiError { status = 429, message = "" }) |> Expect.equal Node.RateLimited
        , test "an exhausted balance is Permanent, not RateLimited" <|
            \_ -> Ai.classify (OutOfCredit { status = 429, message = "" }) |> Expect.equal Node.Permanent
        , test "5xx and 409 are Transient" <|
            \_ ->
                List.map (\status -> Ai.classify (ApiError { status = status, message = "" })) [ 409, 500, 503 ]
                    |> Expect.equal [ Node.Transient, Node.Transient, Node.Transient ]
        , test "a dropped connection is Transient" <|
            \_ -> Ai.classify (Transport Http.NetworkError) |> Expect.equal Node.Transient
        , test "timeouts are Timeout" <|
            \_ ->
                [ Ai.classify (Transport Http.Timeout), Ai.classify (ApiError { status = 408, message = "" }) ]
                    |> Expect.equal [ Node.Timeout, Node.Timeout ]
        , test "a rejected request and an undecodable answer are Permanent" <|
            \_ ->
                [ Ai.classify (ApiError { status = 400, message = "" }), Ai.classify (Transport (Http.BadBody "x")) ]
                    |> Expect.equal [ Node.Permanent, Node.Permanent ]
        , test "the service carries classify and the error text" <|
            \_ ->
                Service.failure Ai.service (ApiError { status = 503, message = "overloaded" })
                    |> Expect.equal (Node.failure Node.Transient "api error 503: overloaded")
        ]
