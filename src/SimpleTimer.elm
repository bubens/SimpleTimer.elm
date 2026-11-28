module SimpleTimer exposing (Timer, backgroundColor, borderColor, cancel, color, create, isIdle, isPaused, isRunning, pause, start, tick, view)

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


type Timer
    = Timer Properties


type alias Properties =
    { duration : Int
    , state : State
    , color : Color
    , borderColor : Color
    , backgroundColor : Color
    }


isRunning : Timer -> Bool
isRunning (Timer properties) =
    case properties.state of
        Running _ ->
            True

        _ ->
            False


isPaused : Timer -> Bool
isPaused (Timer properties) =
    case properties.state of
        Paused _ ->
            True

        _ ->
            False


isIdle : Timer -> Bool
isIdle (Timer properties) =
    properties.state == Idle


isCompleted : Timer -> Bool
isCompleted (Timer properties) =
    properties.state == Completed


create : Int -> Timer
create durationInMs =
    Timer
        { duration = durationInMs
        , state = Idle
        , color = Color.lightOrange
        , borderColor = Color.darkOrange
        , backgroundColor = Color.lightGrey
        }


color : Color -> Timer -> Timer
color newColor (Timer properties) =
    Timer
        { properties
            | color = newColor
        }


backgroundColor : Color -> Timer -> Timer
backgroundColor newBackgroundColor (Timer properties) =
    Timer
        { properties
            | backgroundColor = newBackgroundColor
        }


borderColor : Color -> Timer -> Timer
borderColor newBorderColor (Timer properties) =
    Timer
        { properties
            | borderColor = newBorderColor
        }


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


cancel : Timer -> Timer
cancel (Timer properties) =
    Timer { properties | state = Idle }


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
