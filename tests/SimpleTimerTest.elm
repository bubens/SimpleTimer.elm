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


creation : Test
creation =
    Test.describe "Creating the timer:"
        [ Test.fuzz (Fuzz.intRange 0 9999) "Creates a timer with positive duration" <|
            \t ->
                SimpleTimer.create t
                    |> SimpleTimer.duration
                    |> Expect.equal t
        , Test.fuzz (Fuzz.intRange -9999 0) "Creates a timer with negative duration" <|
            \t ->
                SimpleTimer.create t
                    |> SimpleTimer.duration
                    |> Expect.equal (abs t)
        , Test.test "Creates a timer with zero duration" <|
            \_ ->
                SimpleTimer.create 0
                    |> SimpleTimer.duration
                    |> Expect.equal 0
        ]


querying : Test
querying =
    Test.describe "Querying the timer:"
        [ Test.test "Duration" <|
            \_ ->
                SimpleTimer.create testDuration
                    |> SimpleTimer.duration
                    |> Expect.equal testDuration
        , Test.fuzz (Fuzz.intRange 0 1000) "Elapsed" <|
            \t ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.tick (Time.millisToPosix t)
                    |> SimpleTimer.elapsed
                    |> Expect.equal t
        ]


running : Test
running =
    Test.describe "Running the timer:"
        [ Test.test "Timer idle after creation" <|
            \_ ->
                SimpleTimer.isIdle testTimer
                    |> Expect.equal True
        , Test.test "Timer running after start" <|
            \_ ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.isRunning
                    |> Expect.equal True
        , Test.test "Zero duration timer completes instantly after start" <|
            \_ ->
                SimpleTimer.create 0
                    |> SimpleTimer.start (Time.millisToPosix 100)
                    |> SimpleTimer.isCompleted
                    |> Expect.equal True
        , Test.test "Running timer pauses" <|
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
        , Test.fuzz (Fuzz.intRange 0 500) "Paused timer presevers elapsed time" <|
            \t ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.tick (Time.millisToPosix (t + 100))
                    |> SimpleTimer.pause (Time.millisToPosix (t + 200))
                    |> SimpleTimer.tick (Time.millisToPosix (t + 300))
                    |> SimpleTimer.elapsed
                    |> Expect.equal (t + 200)
        , Test.test "Paused timer resumes after start" <|
            \_ ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.pause (Time.millisToPosix 500)
                    |> SimpleTimer.start (Time.millisToPosix 750)
                    |> SimpleTimer.isRunning
                    |> Expect.equal True
        , Test.test "Timer ticks after being resumed" <|
            \_ ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.pause (Time.millisToPosix 100)
                    |> SimpleTimer.start (Time.millisToPosix 200)
                    |> SimpleTimer.tick (Time.millisToPosix 300)
                    |> SimpleTimer.elapsed
                    |> Expect.equal 200
        , Test.test "Idle timer does not pause" <|
            \_ ->
                SimpleTimer.pause (Time.millisToPosix 100) testTimer
                    |> SimpleTimer.isPaused
                    |> Expect.equal False
        , Test.test "Completed timer does not pause" <|
            \_ ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.tick (Time.millisToPosix testDuration)
                    |> SimpleTimer.pause (Time.millisToPosix (testDuration + 1))
                    |> SimpleTimer.isPaused
                    |> Expect.equal False
        , Test.test "Timer completes" <|
            \_ ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.tick (Time.millisToPosix 1001)
                    |> SimpleTimer.isCompleted
                    |> Expect.equal True
        , Test.test "Timer paused after duration but before tick, completes at next tick" <|
            \_ ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.pause (Time.millisToPosix 1001)
                    |> SimpleTimer.tick (Time.millisToPosix 1002)
                    |> SimpleTimer.isCompleted
                    |> Expect.equal True
        , Test.test "Running timer resets" <|
            \_ ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.reset
                    |> SimpleTimer.isIdle
                    |> Expect.equal True
        , Test.test "Completed timer resets" <|
            \_ ->
                SimpleTimer.start (Time.millisToPosix 0) testTimer
                    |> SimpleTimer.tick (Time.millisToPosix (testDuration + 1))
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
