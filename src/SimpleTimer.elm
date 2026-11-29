module SimpleTimer exposing
    ( Timer
    , create
    , setColor, setBackgroundColor, setBorderColor
    , start, pause, reset
    , tick
    , view
    , isIdle, isRunning, isPaused, isCompleted
    )

{-| This packages provides a simple SVG-based timer.

Create, customize, start, update and view a simple,
graphical timer.

The simplest application of the package:

    module Main exposing (main)

    import Browser
    import Browser.Events
    import Color
    import Html exposing (Html)
    import Html.Events
    import SimpleTimer exposing (Timer)
    import Task
    import Time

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

    main : Program () Model Msg
    main =
        Browser.element
            { init = \_ -> ( init, Cmd.none )
            , view = view
            , update = update
            , subscriptions = subscriptions
            }


# Types

@docs Timer


# Create

@docs create


# Customize

@docs setColor, setBackgroundColor, setBorderColor


# Handle

@docs start, pause, reset


# Update

@docs tick


# View

@docs view


# Check

@docs isIdle, isRunning, isPaused, isCompleted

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


{-| Represents the Timer
-}
type Timer
    = Timer Properties


type alias Properties =
    { duration : Int
    , state : State
    , color : Color
    , borderColor : Color
    , backgroundColor : Color
    }


{-| True if the timer is currently running.
-}
isRunning : Timer -> Bool
isRunning (Timer properties) =
    case properties.state of
        Running _ ->
            True

        _ ->
            False


{-| True if the timer is currently paused.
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


{-| Create a timer with a duration in miliseconds.

Negative durations will be handled as their absolute.
Zero milisecond timer is allowed but completes immediatly.

Preset colors are from the [avh4/elm-color](https://package.elm-lang.org/packages/avh4/elm-color/latest/) package:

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
        }


{-| Set color.

SimpleTimer uses [avh4/elm-colors](https://package.elm-lang.org/packages/avh4/elm-color/latest/) for all things colors.

-}
setColor : Color -> Timer -> Timer
setColor newColor (Timer properties) =
    Timer
        { properties
            | color = newColor
        }


{-| Set backgroundColor.

SimpleTimer uses [avh4/elm-colors](https://package.elm-lang.org/packages/avh4/elm-color/latest/) for all things colors.

-}
setBackgroundColor : Color -> Timer -> Timer
setBackgroundColor newBackgroundColor (Timer properties) =
    Timer
        { properties
            | backgroundColor = newBackgroundColor
        }


{-| Set borderColor.

SimpleTimer uses [avh4/elm-colors](https://package.elm-lang.org/packages/avh4/elm-color/latest/) for all things colors.

-}
setBorderColor : Color -> Timer -> Timer
setBorderColor newBorderColor (Timer properties) =
    Timer
        { properties
            | borderColor = newBorderColor
        }


{-| Start the Time.

To start the timer needs the current Posix-Timestamp.
A simple way to do this:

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
                    | state = Running { started = t, now = t }
                }


{-| Resets the timer.
-}
reset : Timer -> Timer
reset (Timer properties) =
    Timer { properties | state = Idle }


{-| Pause the timer.

To pause the timer needs the current Posix-Timestamp.
A simple way to do this:

    update : Model -> Msg -> ( Model, Cmd Msg )
    update model msg =
        case msg of
            PauseButtonClicked ->
                ( model, Task.perform PauseTimer Time.now )

            PauseTimer now ->
                ( SimpleTimer.pause now model.timer, Cmd.none )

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


{-| Update the timer.

Update by subscribing to onAnimationFrame for the
smoothest animation:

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

        _ ->
            Timer properties


{-| View the timer as SVG with specific width
-}
view : Int -> Timer -> Html msg
view width (Timer properties) =
    let
        viewBoxStr =
            "0 0 " ++ String.fromInt width ++ " " ++ String.fromInt width

        center =
            toFloat width / 2
    in
    Svg.svg
        [ Attr.width <| String.fromInt width
        , Attr.height <| String.fromInt width
        , Attr.viewBox <| viewBoxStr
        ]
        (case properties.state of
            Completed ->
                [ Svg.circle
                    [ Attr.cx (String.fromFloat center)
                    , Attr.cy (String.fromFloat center)
                    , Attr.r (String.fromFloat center)
                    , Attr.fill (Color.toCssString properties.backgroundColor)
                    ]
                    []
                ]

            Idle ->
                [ Svg.circle
                    [ Attr.cx (String.fromFloat center)
                    , Attr.cy (String.fromFloat center)
                    , Attr.r (String.fromFloat (center - 5))
                    , Attr.fill (Color.toCssString properties.color)
                    , Attr.strokeWidth "8"
                    , Attr.stroke (Color.toCssString properties.borderColor)
                    ]
                    []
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
                [ Svg.circle
                    [ Attr.cx (String.fromFloat center)
                    , Attr.cy (String.fromFloat center)
                    , Attr.r (String.fromFloat (center - 5))
                    , Attr.fill (Color.toCssString properties.color)
                    , Attr.strokeWidth "8"
                    , Attr.stroke (Color.toCssString properties.borderColor)
                    ]
                    []
                , Svg.path
                    [ Attr.d <| createPath width fraction
                    , Attr.fill (Color.toCssString properties.backgroundColor)
                    ]
                    []
                ]
        )


createPath : Int -> Float -> String
createPath width fraction =
    let
        fwidth =
            toFloat width

        center =
            fwidth / 2

        radius =
            center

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
            ( radius * cos phi + fwidth / 2
            , radius * sin phi + fwidth / 2
            )
    in
    Path.pathD
        [ M ( center, center )
        , L ( center, 0 )

        --, M target
        , A ( radius, radius ) rotation large clockwise target
        , L ( center, center )
        , Z
        ]
