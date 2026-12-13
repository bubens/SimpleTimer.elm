module Main exposing (main)

import Browser
import Browser.Events
import Html exposing (Html)
import Html.Events
import Task
import Color
import SimpleTimer exposing (Timer)
import Time

type alias Model
    = Timer

type Msg
    = StartButtonClicked
    | ResetButtonClicked
    | PauseButtonClicked
    | StartTimer Time.Posix
    | PauseTimer Time.Posix
    | TickTimer Time.Posix

init : Model
init =
    SimpleTimer.create 10000
        |> SimpleTimer.setColor Color.darkPurple
        |> SimpleTimer.setBorderColor Color.black
        |> SimpleTimer.setBackgroundColor Color.lightPurple

update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        StartButtonClicked ->
            ( model, Task.perform StartTimer Time.now )
        ResetButtonClicked ->
            (SimpleTimer.reset model, Cmd.none)
        
        PauseButtonClicked ->
            (model, Task.perform PauseTimer Time.now)

        StartTimer now ->
            ( SimpleTimer.start now model, Cmd.none )
        
        PauseTimer now ->
            (SimpleTimer.pause now model, Cmd.none)

        TickTimer now ->
            ( SimpleTimer.tick now model, Cmd.none )
        

view : Model -> Html Msg
view model =
    Html.div
        []
        [ 
            SimpleTimer.setBorderWidth 1 model
                |> SimpleTimer.setBackgroundColor Color.white
                |> SimpleTimer.setColor Color.grey
                |> SimpleTimer.setBorderColor Color.black
                |> SimpleTimer.view 320
        , SimpleTimer.setBorderWidth 0.5 model
                |> SimpleTimer.setBackgroundColor Color.lightOrange
                |> SimpleTimer.setColor Color.orange
                |> SimpleTimer.setBorderColor Color.darkOrange
                |> SimpleTimer.view 320
        , SimpleTimer.setBorderWidth 0.05 model
                |> SimpleTimer.setBackgroundColor (Color.rgb255 63 245 210)
                |> SimpleTimer.setColor  (Color.rgb255 255 93 143)
                |> SimpleTimer.setBorderColor (Color.rgb255 24 18 48)
                |> SimpleTimer.view 320
        , Html.div
            []
            [
                Html.button
                    [ Html.Events.onClick StartButtonClicked ]
                    [ Html.text <|
                        if SimpleTimer.isPaused model then
                            "Resume"
                        else
                            "Start" ]
                , Html.button 
                    [Html.Events.onClick PauseButtonClicked ]
                    [ Html.text "Pause"]
                , Html.button
                    [ Html.Events.onClick ResetButtonClicked ]
                    [ Html.text "Reset" ]]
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
        { init = \_ -> (init, Cmd.none)
        , view = view
        , update = update
        , subscriptions = subscriptions
        }