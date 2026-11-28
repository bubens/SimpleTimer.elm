module Main exposing (main)

import Browser exposing (Document)
import Browser.Events exposing (onAnimationFrame)
import Browser.Navigation as Navigation
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import SimpleTimer as SimpleTimer exposing (Timer)
import Task
import Time exposing (Posix)
import Color



-- TYPES


type Msg
    = Frame Posix
    | StartClicked
    | StartTimer Posix
    | PauseClicked
    | PauseTimer Posix
    | CancelTimer



-- UTILS


leftOf : b -> a -> ( a, b )
leftOf right left =
    ( left, right )


rightOf : a -> b -> ( a, b )
rightOf left right =
    ( left, right )



-- MODEL


type alias Model =
    Timer



-- INIT


init : ( Model, Cmd Msg )
init =
    let
        timer = 
            SimpleTimer.create 5000
                |> SimpleTimer.color Color.lightBlue
                |> SimpleTimer.backgroundColor Color.lightGrey
                |> SimpleTimer.borderColor Color.darkBlue
    in
    (timer, Cmd.none )



-- UPDATE


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        StartClicked ->
            ( model, Task.perform StartTimer Time.now )

        StartTimer now ->
            ( SimpleTimer.start now model, Cmd.none )

        PauseClicked ->
            (model, Task.perform PauseTimer Time.now)

        PauseTimer now ->
            (SimpleTimer.pause now model, Cmd.none)

        CancelTimer ->
            (SimpleTimer.cancel model, Cmd.none)

        Frame now ->
            ( SimpleTimer.tick now model, Cmd.none )



-- VIEW


viewTimer : Int -> Model -> Html Msg
viewTimer width model =
    {-if SimpleTimer.isIdle model then
        Html.span
                [ Attr.style "width" (String.fromInt width ++"px")
                , Attr.style "height" (String.fromInt width++"px")
                ]
                [ Html.text "Timer not started!" ]
    else-}
        (SimpleTimer.view width model)

    
            


view : Model -> Html Msg
view model =
    Html.div
        []
        [ Html.div [] [
            Html.button
                [ Events.onClick StartClicked ]
                [ Html.text "Start" ]
            , Html.button
                [Events.onClick PauseClicked]
                [Html.text "Pause"]
            , Html.button
                [Events.onClick CancelTimer]
                [Html.text "Cancel"]
        ]
        , viewTimer 320 model
        , viewTimer 160 model 
        , viewTimer 80 model
        , viewTimer 40 model
        , viewTimer 20 model
        
        ]



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    onAnimationFrame (\posix -> Frame posix)



-- MAIN


main : Program () Model Msg
main =
    Browser.element
        { init = \_ -> init
        , view = view
        , update = update
        , subscriptions = subscriptions
        }
