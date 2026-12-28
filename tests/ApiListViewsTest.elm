module ApiListViewsTest exposing (suite)

import Expect
import Klar.Api as Api
import Klar.Api.ListViews as ListViews
import Klar.Locale as Locale exposing (Locale)
import Klar.Remote as Remote
import Klar.Rule as Rule
import Klar.SavedViews as SavedViews exposing (SavedView)
import Klar.ServerList as ServerList
import Klar.Settings as Settings
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as S


source : ListViews.Source
source =
    { list = "orders"
    , builtIn =
        \locale ->
            [ SavedViews.savedView (Locale.pick locale { nb = "Åpne", en = "Open" }) (Rule.is "status" "open")
                |> SavedViews.withKey "open"
                |> SavedViews.asLocked
            ]
    }


apiClient : Api.Client
apiClient =
    Api.client ""


emptyList : ServerList.State Int String
emptyList =
    (ServerList.init "orders" []).state


suite : Test
suite =
    describe "Klar.Api.ListViews"
        [ test "init starts unloaded and idle" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal False (ListViews.isLoaded ListViews.init)
                    , \_ -> Expect.equal False (ListViews.isSaving ListViews.init)
                    ]
                    ()
        , test "keep ignores saves before views have loaded" <|
            \_ ->
                let
                    ( next, cmd ) =
                        ListViews.keep source apiClient (Just []) ListViews.init
                in
                Expect.all
                    [ \_ -> Expect.equal False (ListViews.isSaving next)
                    , \_ -> Expect.equal Cmd.none cmd
                    ]
                    ()
        , test "Got updates ServerList on current turn and ignores stale turns" <|
            \_ ->
                let
                    ( opened, _ ) =
                        ListViews.open source apiClient Settings.default "visit" ListViews.init

                    loadedViews =
                        source.builtIn Locale.en

                    stale =
                        ListViews.update source apiClient (ListViews.Got 0 (Ok loadedViews)) emptyList opened

                    fresh =
                        ListViews.update source apiClient (ListViews.Got 1 (Ok loadedViews)) emptyList opened
                in
                Expect.all
                    [ \_ -> Expect.equal False (ListViews.isLoaded stale.views)
                    , \_ -> Expect.equal True (ListViews.isLoaded fresh.views)
                    , \_ -> Expect.equal False fresh.ended
                    ]
                    ()
        , test "Got 401 marks session ended and renders localized error banner" <|
            \_ ->
                let
                    ( opened, _ ) =
                        ListViews.open source apiClient (Settings.withLocale Locale.nb Settings.default) "visit" ListViews.init

                    failed =
                        ListViews.update source apiClient (ListViews.Got 1 (Err (Remote.problem Remote.unauthorized))) emptyList opened
                in
                Expect.all
                    [ \_ -> Expect.equal True failed.ended
                    , \_ ->
                        ListViews.view (Settings.withLocale Locale.nb Settings.default) failed.views
                            |> Query.fromHtml
                            |> Query.has [ S.text "Kunne ikke hente lagrede visninger" ]
                    ]
                    ()
        ]
