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
        { init = \_ -> (init, Cmd.none)
        , view = view
        , update = update
        , subscriptions = subscriptions
        }