module SimpleTimer exposing
    ( Timer
    , create
    , setColor, setBackgroundColor, setBorderColor, setBorderWidth
    , start, pause, reset
    , tick
    , view
    , elapsed, duration, isIdle, isRunning, isPaused, isCompleted
    )

{-| A simple timer rendered as an SVG graphic.

Create, customize, start, update, and display a timer.

The following example shows a basic application:

    type alias Model =
        Timer

    type Msg
        = StartButtonClicked
        | StartTimer Time.Posix
        | TickTimer Time.Posix

    init : Model
    init =
        SimpleTimer.create 5000
            |> SimpleTimer.setColor Color.darkPurple
            |> SimpleTimer.setBorderColor Color.black
            |> SimpleTimer.setBackgroundColor Color.lightPurple

    update : Msg -> Model -> ( Model, Cmd Msg )
    update msg model =
        case msg of
            StartButtonClicked ->
                ( model, Task.perform StartTimer Time.now )

            StartTimer now ->
                ( SimpleTimer.start now model, Cmd.none )

            TickTimer now ->
                ( SimpleTimer.tick now model, Cmd.none )

    view : Model -> Html Msg
    view model =
        Html.div
            []
            [ SimpleTimer.view 240 model
            , Html.button
                [ Html.Events.onClick StartButtonClicked ]
                [ Html.text "Start" ]
            ]

    subscriptions : Model -> Sub Msg
    subscriptions model =
        if SimpleTimer.isRunning model then
            Browser.Events.onAnimationFrame TickTimer

        else
            Sub.none


# Types

@docs Timer


# Create

@docs create


# Customize

@docs setColor, setBackgroundColor, setBorderColor, setBorderWidth


# Handle

@docs start, pause, reset


# Update

@docs tick


# View

@docs view


# Query

@docs elapsed, duration, isIdle, isRunning, isPaused, isCompleted

-}

import Color exposing (Color)
import Html exposing (Html)
import Svg
import Svg.Attributes as Attr
import Svg.PathD as Path exposing (Segment(..))
import Time exposing (Posix, posixToMillis)


type State
    = Idle
    | Running { started : Posix, now : Posix }
    | Paused { elapsed : Int }
    | Completed


{-| Represents a timer.
-}
type Timer
    = Timer Properties


type alias Properties =
    { duration : Int
    , state : State
    , color : Color
    , borderColor : Color
    , backgroundColor : Color
    , borderWidth : Float
    }


{-| True if the timer is running.
-}
isRunning : Timer -> Bool
isRunning (Timer properties) =
    case properties.state of
        Running _ ->
            True

        _ ->
            False


{-| True if the timer is paused.
-}
isPaused : Timer -> Bool
isPaused (Timer properties) =
    case properties.state of
        Paused _ ->
            True

        _ ->
            False


{-| True if the timer is idle.
-}
isIdle : Timer -> Bool
isIdle (Timer properties) =
    properties.state == Idle


{-| True if the timer is completed.
-}
isCompleted : Timer -> Bool
isCompleted (Timer properties) =
    properties.state == Completed


{-| Returns the timer's duration in miliseconds.
-}
duration : Timer -> Int
duration (Timer properties) =
    properties.duration


{-| Returns elapsed time in miliseconds.
-}
elapsed : Timer -> Int
elapsed (Timer properties) =
    case properties.state of
        Idle ->
            0

        Running { started, now } ->
            Time.posixToMillis now - Time.posixToMillis started

        Paused p ->
            p.elapsed

        Completed ->
            properties.duration


{-| Creates a timer with the specified duration in milliseconds.

Negative durations are treated as their absolute values. A duration
of zero is allowed; the timer completes immediately when started.

The default colors, from the [avh4/elm-color](https://package.elm-lang.org/packages/avh4/elm-color/latest/) package, are:

  - color: lightOrange
  - borderColor: darkOrange
  - background: lightGrey

-}
create : Int -> Timer
create durationInMs =
    Timer
        { duration = abs durationInMs
        , state = Idle
        , color = Color.lightOrange
        , borderColor = Color.darkOrange
        , backgroundColor = Color.lightGrey
        , borderWidth = 0.8
        }


{-| Sets the width of the outer border of the timer graphic.

Sets the border width. Values from 0 to 1 are treated as ratios
of the element’s width: 0 means no border, and 1 means a border
equal to 10% of the width. Values above 1 are clamped to 1.
Negative values are converted to their absolute values and
processed in the same way as positive values."

-}
setBorderWidth : Float -> Timer -> Timer
setBorderWidth ratio (Timer properties) =
    let
        x =
            if abs ratio > 1 then
                1

            else
                abs ratio
    in
    Timer
        { properties
            | borderWidth = x
        }


{-| Sets the main color of the timer graphic.

SimpleTimer uses [avh4/elm-colors](https://package.elm-lang.org/packages/avh4/elm-color/latest/) for all things colors.

-}
setColor : Color -> Timer -> Timer
setColor newColor (Timer properties) =
    Timer
        { properties
            | color = newColor
        }


{-| Sets the background color of the timer graphic.

SimpleTimer uses [avh4/elm-colors](https://package.elm-lang.org/packages/avh4/elm-color/latest/) for all things colors.

-}
setBackgroundColor : Color -> Timer -> Timer
setBackgroundColor newBackgroundColor (Timer properties) =
    Timer
        { properties
            | backgroundColor = newBackgroundColor
        }


{-| Sets the color of the border around the timer graphic.

SimpleTimer uses [avh4/elm-colors](https://package.elm-lang.org/packages/avh4/elm-color/latest/) for all things colors.

-}
setBorderColor : Color -> Timer -> Timer
setBorderColor newBorderColor (Timer properties) =
    Timer
        { properties
            | borderColor = newBorderColor
        }


{-| Starts the timer using the current POSIX timestamp.

If the timer has a duration of zero, it completes immediately.

For example, request the current time with `Time.now`, then pass it to `start`.

    update : Model -> Msg -> ( Model, Cmd Msg )
    update model msg =
        case msg of
            StartButtonClicked ->
                ( model, Task.perform StartTimer Time.now )

            StartTimer now ->
                ( SimpleTimer.start now model.timer, Cmd.none )

-}
start : Posix -> Timer -> Timer
start t (Timer properties) =
    case properties.state of
        Paused times ->
            let
                startTime =
                    posixToMillis t
                        - times.elapsed
                        |> Time.millisToPosix
            in
            Timer
                { properties
                    | state = Running { started = startTime, now = t }
                }

        _ ->
            Timer
                { properties
                    | state =
                        if properties.duration == 0 then
                            Completed

                        else
                            Running { started = t, now = t }
                }


{-| Resets the timer to its initial state while preserving its duration.
-}
reset : Timer -> Timer
reset (Timer properties) =
    Timer { properties | state = Idle }


{-| Pauses the timer using the current POSIX timestamp.

For example, request the current time with `Time.now`, then pass it to `pause`:

    update : Model -> Msg -> ( Model, Cmd Msg )
    update model msg =
        case msg of
            PauseButtonClicked ->
                ( model, Task.perform PauseTimer Time.now )

            PauseTimer now ->
                ( SimpleTimer.pause now model.timer, Cmd.none )

To resume the timer, call `start` with the current timestamp.

-}
pause : Posix -> Timer -> Timer
pause now (Timer properties) =
    case properties.state of
        Running started ->
            let
                currentlyElapsed =
                    posixToMillis now - posixToMillis started.started
            in
            Timer
                { properties
                    | state =
                        Paused { elapsed = currentlyElapsed }
                }

        _ ->
            Timer properties


{-| Updates the timer with the current POSIX timestamp.

For smooth animation, subscribe to `Browser.Events.onAnimationFrame` while the
timer is running.

    subscriptions : Model -> Sub Msg
    subscriptions model =
        if (SimpleTimer.isRunning model.timer) then
            Browser.Events.onAnimationFrame (\posix -> TickTimer posix)
        else
            Sub.none

    update : Model -> (Model, Cmd msg)
    update model =
        TickTimer posix ->
            SimpleTimer.tick posix model.timer

-}
tick : Posix -> Timer -> Timer
tick now (Timer properties) =
    case properties.state of
        Running started ->
            let
                passed =
                    posixToMillis now - posixToMillis started.started
            in
            if passed >= properties.duration then
                Timer
                    { properties
                        | state = Completed
                    }

            else
                Timer
                    { properties
                        | state = Running { started | now = now }
                    }

        Paused prop ->
            if prop.elapsed >= properties.duration then
                Timer
                    { properties
                        | state = Completed
                    }

            else
                Timer properties

        _ ->
            Timer properties


{-| Displays the timer as an SVG graphic with the specified width.
-}
view : Int -> Timer -> Html msg
view width (Timer properties) =
    let
        viewBoxStr =
            "-1 -1 102 102"

        borderWidth =
            if (properties.borderWidth * 10) > 10 then
                10

            else
                properties.borderWidth * 10

        outerCircle =
            Svg.circle
                [ Attr.cx "50"
                , Attr.cy "50"
                , Attr.r "50"
                , Attr.strokeWidth "0"
                , Attr.fill (Color.toCssString properties.borderColor)
                ]
                []

        innerCircle =
            Svg.circle
                [ Attr.cx "50"
                , Attr.cy "50"
                , Attr.strokeWidth "0"
                , Attr.r <| String.fromFloat (50 - borderWidth)
                , Attr.fill (Color.toCssString properties.color)
                ]
                []
    in
    Svg.svg
        [ Attr.width (String.fromInt width)
        , Attr.height (String.fromInt width)
        , Attr.viewBox viewBoxStr
        ]
        (case properties.state of
            Completed ->
                [ Svg.circle
                    [ Attr.cx "50"
                    , Attr.cy "50"
                    , Attr.r "50"
                    , Attr.strokeWidth "0"
                    , Attr.fill (Color.toCssString properties.backgroundColor)
                    ]
                    []
                ]

            Idle ->
                [ outerCircle
                , innerCircle
                ]

            _ ->
                let
                    ( now, started ) =
                        case properties.state of
                            Running times ->
                                ( posixToMillis times.now, posixToMillis times.started )

                            Paused times ->
                                ( times.elapsed, 0 )

                            _ ->
                                ( properties.duration, 0 )

                    fraction =
                        if properties.duration == 0 then
                            0

                        else
                            toFloat (now - started) / toFloat properties.duration
                in
                [ outerCircle
                , innerCircle
                , Svg.path
                    [ Attr.d <| createPath fraction
                    , Attr.fill (Color.toCssString properties.backgroundColor)
                    , Attr.strokeWidth ".4"
                    , Attr.stroke (Color.toCssString properties.backgroundColor)
                    ]
                    []
                ]
        )


createPath : Float -> String
createPath fraction =
    let
        rotation =
            0

        large =
            if fraction >= 0.5 then
                True

            else
                False

        clockwise =
            True

        phi =
            fraction * (2 * pi) - pi / 2

        target =
            ( 50 * cos phi + 50
            , 50 * sin phi + 50
            )
    in
    Path.pathD
        [ M ( 50, 50 )
        , L ( 50, 0 )

        --, M target
        , A ( 50, 50 ) rotation large clockwise target
        , L ( 50, 50 )
        , Z
        ]
