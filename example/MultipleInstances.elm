module MultipleInstances exposing (main)

import Browser
import Browser.Events
import Html exposing (Html)
import Html.Events
import Task
import Color
import SimpleTimer exposing (Timer)
import BeautifulExample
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
            SimpleTimer.setBorderWidth 0.1 model
                |> SimpleTimer.setBackgroundColor Color.lightGrey
                |> SimpleTimer.setColor Color.darkGrey
                |> SimpleTimer.setBorderColor Color.black
                |> SimpleTimer.view 320
        , SimpleTimer.setBorderWidth 0.5 model
                |> SimpleTimer.setBackgroundColor Color.lightOrange
                |> SimpleTimer.setColor Color.orange
                |> SimpleTimer.setBorderColor Color.darkOrange
                |> SimpleTimer.view 320
        , SimpleTimer.setBorderWidth 1 model
                |> SimpleTimer.setBackgroundColor (Color.rgb255  240 245  75)
                |> SimpleTimer.setColor  (Color.rgb255  255  61 154)
                |> SimpleTimer.setBorderColor (Color.rgb255  76  29 149)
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
    BeautifulExample.element
      { title = "Multiple Instances of the same timer."
        , details =
            Just "A single timer, controlled by one set of controls, is rendered multiple times, each with a different color or design."
        , color = Just Color.lightPurple
        , maxWidth = 1200
        , githubUrl = Just "https://github.com/bubens/SimpleTimer.elm"
        , documentationUrl = Nothing
        }
         
        { init = \_ -> (init, Cmd.none)
        , view = view
        , update = update
        , subscriptions = subscriptions
        }