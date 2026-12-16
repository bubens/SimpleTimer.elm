module SingleTimer exposing (main)

import Browser
import Browser.Events
import Html exposing (Html)
import Color
import SimpleTimer exposing (Timer)
import BeautifulExample
import Time exposing (Posix)
import Task

type alias Model
    = Timer

type Msg
    = Start Posix
    | Tick Posix

init : Model
init =
    SimpleTimer.create 60000
        |> SimpleTimer.setColor Color.darkPurple
        |> SimpleTimer.setBorderColor Color.black
        |> SimpleTimer.setBackgroundColor Color.lightPurple
        |> SimpleTimer.setBorderWidth 0.5

update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Start now ->
            (SimpleTimer.start now model, Cmd.none)
        Tick now ->
            (SimpleTimer.tick now model, Cmd.none )
        

view : Model -> Html Msg
view model =
    SimpleTimer.view 480 model


subscriptions : Model -> Sub Msg
subscriptions model =
    if SimpleTimer.isRunning model then
        Browser.Events.onAnimationFrame Tick
    else
        Sub.none

main : Program () Model Msg
main =
    BeautifulExample.element
      { title = "Simplest SimpleTimer."
        , details =
            Just "Auto-running one minute timer."
        , color = Just Color.lightPurple
        , maxWidth = 500
        , githubUrl = Just "https://github.com/bubens/SimpleTimer.elm"
        , documentationUrl = Nothing
        }
         
        { init = \_ -> (init, Task.perform Start Time.now)
        , view = view
        , update = update
        , subscriptions = subscriptions
        }