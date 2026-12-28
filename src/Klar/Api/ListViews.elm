module Klar.Api.ListViews exposing
    ( Source, State, Msg(..), init, isLoaded, isSaving
    , open, keep, update, view
    )

{-| Per-user saved views for a `Klar.ServerList` page, backed by `Klar.Api.views` and
`Klar.Api.saveViews`. Because each save replaces the whole list, this module refuses to
save before views have loaded, defers reads while a save is in flight or failed, and
ignores stale answers.

Zero functions are stored in `State` or `Msg`: pass `Source` and `Api.Client` to
`open`, `keep`, `update`, and `view`.

Use when: a page pairs `Klar.ServerList` with `klar-go`'s `ServeViews`.
Do not use when: views are only kept in memory (let `ServerList` own them directly).
Quick path: `init`, `open`, `keep`, `update`, `view`


# Configuration and state

@docs Source, State, Msg, init, isLoaded, isSaving


# Updating and rendering

@docs open, keep, update, view

-}

import Html exposing (Html)
import Klar.Api as Api
import Klar.ErrorState as ErrorState
import Klar.Locale as Locale exposing (Locale)
import Klar.Remote as Remote exposing (Remote)
import Klar.SavedViews exposing (SavedView)
import Klar.ServerList as ServerList
import Klar.Settings as Settings exposing (Settings)


{-| The server list key and the built-in views for each locale.
-}
type alias Source =
    { list : String
    , builtIn : Locale -> List SavedView
    }


{-| Saved-view synchronization state. Holds no functions.
-}
type State
    = State
        { stored : Remote (List SavedView)
        , saving : Remote ()
        , turn : Int
        , readLater : Bool
        , locale : Locale
        , keys : Api.Keys
        }


{-| Messages produced by `open`, `keep`, `update`, and `view`. Holds no functions.
-}
type Msg
    = Read
    | Got Int (Result Remote.Problem (List SavedView))
    | SaveAgain
    | Saved Int (Api.Reply ())


{-| Initial unloaded saved-views state.
-}
init : State
init =
    State
        { stored = Remote.NotAsked
        , saving = Remote.Loaded ()
        , turn = 0
        , readLater = False
        , locale = Locale.default
        , keys = Api.keys ""
        }


{-| Whether the user's saved views have finished loading.
-}
isLoaded : State -> Bool
isLoaded (State s) =
    case s.stored of
        Remote.Loaded _ ->
            True

        _ ->
            False


{-| Whether a save request is currently in flight.
-}
isSaving : State -> Bool
isSaving (State s) =
    s.saving == Remote.Loading


{-| Loads views when the page is opened for the first time, after a load failure, or when
the built-in view labels changed with the locale.
-}
open : Source -> Api.Client -> Settings -> String -> State -> ( State, Cmd Msg )
open source api settings seed ((State s) as current) =
    let
        locale =
            Settings.locale settings

        names language =
            List.map .name (source.builtIn language)
    in
    case s.stored of
        Remote.NotAsked ->
            read source api (State { s | locale = locale, keys = Api.keys (seed ++ "-views") })

        Remote.Failed _ ->
            read source api (State { s | locale = locale })

        _ ->
            if names locale == names s.locale then
                ( State { s | locale = locale }, Cmd.none )

            else
                read source api (State { s | locale = locale })


read : Source -> Api.Client -> State -> ( State, Cmd Msg )
read source api (State s) =
    let
        turn =
            s.turn + 1
    in
    case s.saving of
        Remote.Loaded () ->
            ( State { s | stored = Remote.Loading, turn = turn, readLater = False }
            , Api.send (Api.withLocale s.locale api) (Api.views source.list (source.builtIn s.locale)) (Got turn)
            )

        _ ->
            ( State { s | readLater = True }, Cmd.none )


{-| Persists the `save` list emitted by a `ServerList.Step` once views have loaded.
-}
keep : Source -> Api.Client -> Maybe (List SavedView) -> State -> ( State, Cmd Msg )
keep source api changed ((State s) as current) =
    case ( changed, s.stored ) of
        ( Just all, Remote.Loaded _ ) ->
            let
                turn =
                    s.turn + 1

                ( keys, request ) =
                    Api.saveViews source.list all s.keys
            in
            ( State { s | keys = keys, saving = Remote.Loading, turn = turn }
            , Api.send (Api.withLocale s.locale api) request (Saved turn)
            )

        _ ->
            ( current, Cmd.none )


{-| Applies a `Msg`, returning the next `State`, a `Cmd`, the `ServerList.Step` to pass
to your list's `follow`, and whether the server reported an ended session (`401`).
-}
update :
    Source
    -> Api.Client
    -> Msg
    -> ServerList.State id row
    -> State
    -> { views : State, cmd : Cmd Msg, step : ServerList.Step id row, ended : Bool }
update source api msg list ((State s) as current) =
    let
        same =
            { state = list, cmd = Cmd.none, requests = [], save = Nothing }

        only ( nextViews, cmd ) =
            { views = nextViews, cmd = cmd, step = same, ended = False }
    in
    case msg of
        Read ->
            only (read source api current)

        Got turn result ->
            if turn /= s.turn then
                only ( current, Cmd.none )

            else
                { views = State { s | stored = Remote.settle s.stored result }
                , cmd = Cmd.none
                , step = result |> Result.map (\loaded -> ServerList.setViews loaded list) |> Result.withDefault same
                , ended = hasEnded result
                }

        SaveAgain ->
            only (keep source api (Just (ServerList.savedViews list)) current)

        Saved turn reply ->
            let
                ( keys, result ) =
                    Api.settle reply s.keys

                settled =
                    State { s | keys = keys }
            in
            if turn /= s.turn then
                { views = settled, cmd = Cmd.none, step = same, ended = hasEnded result }

            else
                case result of
                    Ok () ->
                        let
                            after =
                                State { s | keys = keys, saving = Remote.Loaded () }
                        in
                        if s.readLater then
                            only (read source api after)

                        else
                            only ( after, Cmd.none )

                    Err problem ->
                        { views = State { s | keys = keys, saving = Remote.Failed problem }
                        , cmd = Cmd.none
                        , step = same
                        , ended = Api.sessionEnded problem
                        }


hasEnded : Result Remote.Problem a -> Bool
hasEnded res =
    case res of
        Err problem ->
            Api.sessionEnded problem

        Ok _ ->
            False


{-| Renders a compact retryable error notice when loading or saving views failed.
Renders nothing while loading or healthy.
-}
view : Settings -> State -> Html Msg
view settings (State s) =
    let
        lang =
            Settings.locale settings
    in
    case s.saving of
        Remote.Failed problem ->
            ErrorState.view
                [ ErrorState.compact
                , ErrorState.onRetry SaveAgain
                , ErrorState.settings settings
                ]
                (Remote.withTitle (Locale.pick lang { nb = "Kunne ikke lagre visninger", en = "Could not save views" }) problem)

        _ ->
            case s.stored of
                Remote.Failed problem ->
                    ErrorState.view
                        [ ErrorState.compact
                        , ErrorState.onRetry Read
                        , ErrorState.settings settings
                        ]
                        (Remote.withTitle (Locale.pick lang { nb = "Kunne ikke hente lagrede visninger", en = "Could not load saved views" }) problem)

                _ ->
                    Html.text ""
