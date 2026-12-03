module SimpleTimerTest exposing (..)

import Expect
import Fuzz
import SimpleTimer exposing (Timer)
import Test exposing (Test)
import Time


testDuration : Int
testDuration =
    1000


testTimer : Timer
testTimer =
    SimpleTimer.create testDuration


querying : Test
querying =
    Test.describe "Querying"
        [ Test.fuzz Fuzz.int "Duration" <|
            \t ->
                SimpleTimer.create t
                    |> SimpleTimer.duration
                    |> Expect.equal (abs t)
        , Test.fuzz (Fuzz.intRange 0 1000) "Ellapsed" <|
            \t ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.tick (Time.millisToPosix t)
                    |> SimpleTimer.elapsed
                    |> Expect.equal t
        ]


states : Test
states =
    Test.describe "State changes"
        [ Test.test "Idle Timer" <|
            \_ ->
                SimpleTimer.isIdle testTimer
                    |> Expect.equal True
        , Test.fuzz (Fuzz.intRange 0 1000) "Not idle anymore" <|
            \t ->
                SimpleTimer.start (Time.millisToPosix t) testTimer
                    |> SimpleTimer.isIdle
                    |> Expect.equal False
        , Test.test "Timer starts" <|
            \_ ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.isRunning
                    |> Expect.equal True
        , Test.test "Timer pauses" <|
            \_ ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.pause (Time.millisToPosix 500)
                    |> SimpleTimer.isPaused
                    |> Expect.equal True
        , Test.fuzz (Fuzz.intRange 0 900) "Paused timer doesn't tick" <|
            \t ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.pause (Time.millisToPosix t)
                    |> SimpleTimer.tick (Time.millisToPosix (t + 50))
                    |> SimpleTimer.elapsed
                    |> Expect.equal t
        , Test.test "Timer resumes" <|
            \_ ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.pause (Time.millisToPosix 500)
                    |> SimpleTimer.start (Time.millisToPosix 750)
                    |> SimpleTimer.isRunning
                    |> Expect.equal True
        , Test.test "Timer completes" <|
            \_ ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.tick (Time.millisToPosix 1001)
                    |> SimpleTimer.isCompleted
                    |> Expect.equal True
        , Test.test "Running timer resets" <|
            \_ ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.reset
                    |> SimpleTimer.isIdle
                    |> Expect.equal True
        , Test.fuzz (Fuzz.intRange 0 testDuration) "Paused timer resets" <|
            \t ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.pause (Time.millisToPosix t)
                    |> SimpleTimer.reset
                    |> SimpleTimer.isIdle
                    |> Expect.equal True
        ]
