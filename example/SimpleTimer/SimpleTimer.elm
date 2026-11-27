module SimpleTimer exposing (State(..), Timer, cancel, create, isIdle, isPaused, isRunning, pause, start, tick, view)

import Html exposing (Html)
import Html.Attributes exposing (property)
import Svg
import Svg.Attributes as Attr
import Svg.PathD as Path exposing (Segment(..))
import Time exposing (Posix, posixToMillis)


type State
    = Running { started : Posix, now : Posix }
    | Paused { elapsed : Int }
    | Idle


type Timer
    = Timer Properties


type alias Properties =
    { duration : Int
    , state : State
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


create : Int -> Timer
create durationInMs =
    Timer
        { duration = durationInMs
        , state = Idle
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


pause : Timer -> Timer
pause (Timer properties) =
    case properties.state of
        Running started ->
            let
                currentlyElapsed =
                    posixToMillis started.now - posixToMillis started.started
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
                    posixToMillis started.now - posixToMillis started.started
            in
            if passed >= properties.duration then
                cancel (Timer properties)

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
        ( now, started ) =
            case properties.state of
                Running times ->
                    ( posixToMillis times.now, posixToMillis times.started )

                Paused times ->
                    ( times.elapsed, 0 )

                _ ->
                    ( 0, 0 )

        fraction =
            toFloat (now - started) / toFloat properties.duration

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
        [ Svg.circle
            [ Attr.cx <| String.fromFloat center
            , Attr.cy <| String.fromFloat center
            , Attr.r <| String.fromFloat <| center - 5
            , Attr.fill "#FF0000"
            , Attr.strokeWidth "8"
            , Attr.stroke "#000000"
            ]
            []
        , Svg.path
            [ Attr.d <| createPath width fraction
            , Attr.stroke "#000000"
            , Attr.strokeWidth "0"
            , Attr.fill "#EEEEEE"
            ]
            []
        ]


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
