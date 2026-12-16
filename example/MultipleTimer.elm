module MultipleTimer exposing (main)

import Browser
import Browser.Events
import Html exposing (Html)
import Html.Attributes
import Html.Events
import Task
import Color
import SimpleTimer exposing (Timer)
import BeautifulExample
import Time exposing (Posix)

type alias Model
    = List Timer

type Msg
    = StartTimers Posix
    | TickTimers Posix
    | PauseResumeTimer Int Posix
    | TimerClicked Int


init : Model
init =
    List.repeat 50 
        (SimpleTimer.create 30000
            |> SimpleTimer.setBorderWidth 0.3) 
        

update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        StartTimers now ->
            (List.map (SimpleTimer.start now) model, Cmd.none)
        TickTimers now -> 
            (List.map (SimpleTimer.tick now) model, Cmd.none)
        TimerClicked index ->
            (model, Task.perform (PauseResumeTimer index) Time.now)
        PauseResumeTimer index now ->
            (List.indexedMap 
                (\i timer ->
                    if index == i then
                        if SimpleTimer.isRunning timer then
                            SimpleTimer.pause now timer
                        else
                            SimpleTimer.start now timer
                    else
                        timer
                )
                model
            , Cmd.none)
            
        

view : Model -> Html Msg
view model =
    Html.div
        []
        (List.indexedMap 
            (\i timer ->
                let
                    renderedTimer =
                        if SimpleTimer.isPaused timer then
                            SimpleTimer.setBackgroundColor Color.lightGrey timer
                                |> SimpleTimer.setColor Color.grey
                                |> SimpleTimer.setBorderColor Color.darkGrey
                        else
                            timer
                in
                if SimpleTimer.isCompleted timer then
                    Html.span
                        [ Html.Attributes.style "display" "inline-block"
                        , Html.Attributes.style "width" "120px"
                        , Html.Attributes.style "height" "120px"
                        , Html.Attributes.style "fontSize" "1.5em"
                        , Html.Attributes.style "textAlign" "center"
                        ]
                        [Html.text "Done"]
                else
                    Html.span
                        [Html.Events.onClick <| TimerClicked i]
                        [SimpleTimer.view 120 renderedTimer]
            )
            model
        )

subscriptions : Model -> Sub Msg
subscriptions model =
    Browser.Events.onAnimationFrame TickTimers


main : Program () Model Msg
main =
    BeautifulExample.element
      { title = "Multiple Timers."
        , details =
            Just "50 independent 30s timer. Click to toggle pause."
        , color = Just Color.orange
        , maxWidth = 1200
        , githubUrl = Just "https://github.com/bubens/SimpleTimer.elm"
        , documentationUrl = Nothing
        }
         
        { init = \_ -> (init, Task.perform StartTimers Time.now)
        , view = view
        , update = update
        , subscriptions = subscriptions
        }