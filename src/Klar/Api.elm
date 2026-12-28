module Klar.Api exposing
    ( Client, client, withRelativePaths, withLocale, withTimeout, withHeader, send, sendMultipart, toTask, upload, uploadFile, fromHttpResponse
    , Request, custom, mapAnswer, get, query, requestMethod, requestUrl, requestHeaders, requestBody, readRequest, Answer(..), read
    , Keys, keys, clearOpen, write, writeAnew, Reply, settle, result, newKey, newKeys
    , submissionError, sessionEnded, code, fields
    , listParams, queryParams, pageDecoder
    , savePreferences
    , views, saveViews
    , Notification, Inbox, inbox, markRead, dismiss
    )

{-| Elm client for [klar-go](https://github.com/davidtoska/klar-go) servers: built-in
`elm/http` transport, opaque requests and clients, `Idempotency-Key` tracking, error
decoding into `Remote.Problem`, server list query helpers, saved views, preferences, and
notifications.

Use when: your backend speaks the klar-go HTTP protocol.
Do not use when: your backend uses a completely different protocol (map errors to
`Remote.Problem` directly).
Quick path: `client`, `withLocale`, `send`, `keys`, `write`, `settle`, `submissionError`

    import Klar.Api as Api

    api : Api.Client
    api =
        Api.client ""
            |> Api.withLocale model.locale

    loadOrders : Cmd Msg
    loadOrders =
        Api.send api (Api.get "/api/orders" (Api.pageDecoder orderDecoder)) GotOrders


# Client and transport

@docs Client, client, withRelativePaths, withLocale, withTimeout, withHeader, send, sendMultipart, toTask, upload, uploadFile, fromHttpResponse


# Requests and responses

@docs Request, custom, mapAnswer, get, query, requestMethod, requestUrl, requestHeaders, requestBody, readRequest, Answer, read


# Idempotent writes

@docs Keys, keys, clearOpen, write, writeAnew, Reply, settle, result, newKey, newKeys


# Refusals and form errors

@docs submissionError, sessionEnded, code, fields


# Lists

@docs listParams, queryParams, pageDecoder


# Preferences

@docs savePreferences


# Saved views

@docs views, saveViews


# Notifications

@docs Notification, Inbox, inbox, markRead, dismiss

-}

import Dict exposing (Dict)
import File exposing (File)
import Http
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Klar.Form.Submission as Submission
import Klar.Locale as Locale exposing (Locale)
import Klar.Remote as Remote
import Klar.Rule exposing (Rule)
import Klar.SavedViews as SavedViews exposing (SavedView)
import Klar.ServerList as ServerList
import Klar.Settings as Settings exposing (Settings)
import Klar.Table as Table
import Task exposing (Task)
import Time
import Url.Builder



-- CLIENT


{-| Configuration for sending requests: base URL prefix, relative-path handling, optional
`Accept-Language`, timeout in milliseconds, and extra headers.
-}
type Client
    = Client
        { baseUrl : String
        , relativePaths : Bool
        , locale : Maybe Locale
        , timeoutMs : Float
        , headers : List ( String, String )
        }


{-| Creates a `Client` targeting `baseUrl` (for example `""` or `"/api/v1"`).
Defaults to a 20,000 ms timeout and no forced `Accept-Language` header.
-}
client : String -> Client
client baseUrl =
    Client
        { baseUrl = trimTrailingSlashes (String.trim baseUrl)
        , relativePaths = False
        , locale = Nothing
        , timeoutMs = 20000
        , headers = []
        }


{-| Strips a leading `/` from root-relative paths when `baseUrl` is empty, so an app
works both at `/` and mounted under a path prefix such as `/calendar-app/`.
Absolute `http://` and `https://` URLs are left untouched.
-}
withRelativePaths : Client -> Client
withRelativePaths (Client cfg) =
    Client { cfg | relativePaths = True }


{-| Sets the `Accept-Language` header sent on every request from this client.
-}
withLocale : Locale -> Client -> Client
withLocale locale (Client cfg) =
    Client { cfg | locale = Just locale }


{-| Overrides the request timeout in milliseconds (clamped to at least 1,000 ms).
-}
withTimeout : Float -> Client -> Client
withTimeout ms (Client cfg) =
    Client { cfg | timeoutMs = max 1000 ms }


{-| Adds a default HTTP header to every request sent with this client.
-}
withHeader : String -> String -> Client -> Client
withHeader name value (Client cfg) =
    Client { cfg | headers = cfg.headers ++ [ ( name, value ) ] }


resolveUrl : Client -> String -> String
resolveUrl (Client cfg) rawUrl =
    if isAbsoluteUrl rawUrl then
        rawUrl

    else if cfg.baseUrl /= "" then
        let
            suffix =
                if String.startsWith "/" rawUrl then
                    rawUrl

                else
                    "/" ++ rawUrl
        in
        cfg.baseUrl ++ suffix

    else if cfg.relativePaths && String.startsWith "/" rawUrl then
        String.dropLeft 1 rawUrl

    else
        rawUrl


isAbsoluteUrl : String -> Bool
isAbsoluteUrl url =
    String.startsWith "http://" url || String.startsWith "https://" url


trimTrailingSlashes : String -> String
trimTrailingSlashes text =
    if String.endsWith "/" text then
        trimTrailingSlashes (String.dropRight 1 text)

    else
        text


clientHeaders : Client -> List Http.Header
clientHeaders (Client cfg) =
    let
        langHeader =
            case cfg.locale of
                Just locale ->
                    [ Http.header "Accept-Language" (Locale.toCode locale) ]

                Nothing ->
                    []
    in
    langHeader ++ List.map (\( name, value ) -> Http.header name value) cfg.headers



-- REQUESTS


{-| Opaque description of an HTTP request and how its response is decoded into `answer`.
Keep `Request` values transient; never store them in your `Model` or `Msg`.
-}
type Request answer
    = Request
        { method : String
        , url : String
        , headers : List ( String, String )
        , body : Maybe Encode.Value
        , decode : Answer -> answer
        }


{-| Builds a custom `Request`. Prefer `get`, `query`, `write`, or `writeAnew` for standard
klar-go endpoints.
-}
custom :
    { method : String
    , url : String
    , headers : List ( String, String )
    , body : Maybe Encode.Value
    }
    -> (Answer -> answer)
    -> Request answer
custom spec decode =
    Request
        { method = spec.method
        , url = spec.url
        , headers = spec.headers
        , body = spec.body
        , decode = decode
        }


{-| Transforms the raw `Answer` before the request decodes it (useful for adapting legacy
or third-party error payloads into klar-go's shape).
-}
mapAnswer : (Answer -> Answer) -> Request answer -> Request answer
mapAnswer transform (Request req) =
    Request { req | decode = transform >> req.decode }


{-| Returns the HTTP method of a `Request`.
-}
requestMethod : Request answer -> String
requestMethod (Request req) =
    req.method


{-| Returns the URL of a `Request`.
-}
requestUrl : Request answer -> String
requestUrl (Request req) =
    req.url


{-| Returns the headers attached to a `Request`.
-}
requestHeaders : Request answer -> List ( String, String )
requestHeaders (Request req) =
    req.headers


{-| Returns the JSON body of a `Request`, if any.
-}
requestBody : Request answer -> Maybe Encode.Value
requestBody (Request req) =
    req.body


{-| Decodes an `Answer` using the decoder carried by a `Request`. Useful in tests.
-}
readRequest : Answer -> Request answer -> answer
readRequest answer (Request req) =
    req.decode answer



-- EXECUTION


{-| Sends a `Request` using `Client`.
-}
send : Client -> Request answer -> (answer -> msg) -> Cmd msg
send ((Client cfg) as c) (Request req) toMsg =
    Http.request
        { method = req.method
        , headers = clientHeaders c ++ List.map (\( name, value ) -> Http.header name value) req.headers
        , url = resolveUrl c req.url
        , body = req.body |> Maybe.map Http.jsonBody |> Maybe.withDefault Http.emptyBody
        , expect = Http.expectStringResponse (either >> toMsg) (fromHttpResponse >> req.decode >> Ok)
        , timeout = Just cfg.timeoutMs
        , tracker = Nothing
        }


{-| Sends a `Request` with a multipart body instead of JSON (for idempotent file writes
whose reply is settled with `settle`).
-}
sendMultipart :
    Client
    -> { tracker : Maybe String, parts : List Http.Part }
    -> Request answer
    -> (answer -> msg)
    -> Cmd msg
sendMultipart ((Client cfg) as c) multi (Request req) toMsg =
    Http.request
        { method = req.method
        , headers = clientHeaders c ++ List.map (\( name, value ) -> Http.header name value) req.headers
        , url = resolveUrl c req.url
        , body = Http.multipartBody multi.parts
        , expect = Http.expectStringResponse (either >> toMsg) (fromHttpResponse >> req.decode >> Ok)
        , timeout = Just cfg.timeoutMs
        , tracker = multi.tracker
        }


{-| Runs a `Request` returning a `Result` as an `elm/core` `Task`.
-}
toTask : Client -> Request (Result problem a) -> Task problem a
toTask ((Client cfg) as c) (Request req) =
    Http.task
        { method = req.method
        , headers = clientHeaders c ++ List.map (\( name, value ) -> Http.header name value) req.headers
        , url = resolveUrl c req.url
        , body = req.body |> Maybe.map Http.jsonBody |> Maybe.withDefault Http.emptyBody
        , resolver = Http.stringResolver (fromHttpResponse >> req.decode)
        , timeout = Just cfg.timeoutMs
        }


{-| Sends a multipart `POST` upload carrying an `Idempotency-Key` and optional tracker.
-}
upload :
    Client
    -> { url : String, key : String, tracker : Maybe String, parts : List Http.Part }
    -> Decoder a
    -> (Result Remote.Problem a -> msg)
    -> Cmd msg
upload ((Client cfg) as c) spec decoder toMsg =
    Http.request
        { method = "POST"
        , headers = clientHeaders c ++ [ Http.header "Idempotency-Key" spec.key ]
        , url = resolveUrl c spec.url
        , body = Http.multipartBody spec.parts
        , expect = Http.expectStringResponse toMsg (fromHttpResponse >> read decoder)
        , timeout = Just cfg.timeoutMs
        , tracker = spec.tracker
        }


{-| Convenience wrapper around `upload` for a single file plus optional string form fields.
-}
uploadFile :
    Client
    ->
        { url : String
        , key : String
        , tracker : Maybe String
        , field : String
        , file : File
        , extra : List ( String, String )
        }
    -> Decoder a
    -> (Result Remote.Problem a -> msg)
    -> Cmd msg
uploadFile c spec decoder toMsg =
    let
        parts =
            List.map (\( name, value ) -> Http.stringPart name value) spec.extra
                ++ [ Http.filePart spec.field spec.file ]
    in
    upload c
        { url = spec.url
        , key = spec.key
        , tracker = spec.tracker
        , parts = parts
        }
        decoder
        toMsg


{-| Converts an `elm/http` string response into an `Answer`.
-}
fromHttpResponse : Http.Response String -> Answer
fromHttpResponse response =
    case response of
        Http.GoodStatus_ meta text ->
            Answered meta.statusCode text

        Http.BadStatus_ meta text ->
            Answered meta.statusCode text

        Http.Timeout_ ->
            TimedOut

        Http.NetworkError_ ->
            NoAnswer

        Http.BadUrl_ url ->
            BadUrl url


either : Result a a -> a
either res =
    case res of
        Ok value ->
            value

        Err value ->
            value



-- RESPONSES


{-| What an HTTP request returned, independent of `elm/http` internals so tests can
construct responses directly.
-}
type Answer
    = Answered Int String
    | TimedOut
    | NoAnswer
    | BadUrl String


{-| A `GET` request. An empty 200-299 body is decoded as JSON `null`.
-}
get : String -> Decoder a -> Request (Result Remote.Problem a)
get url decoder =
    custom { method = "GET", url = url, headers = [], body = Nothing } (read decoder)


{-| A `POST` query without an `Idempotency-Key` (for read-only POST queries or sign-in).
For mutations, use `write` or `writeAnew`.
-}
query : String -> Encode.Value -> Decoder a -> Request (Result Remote.Problem a)
query url body decoder =
    custom { method = "POST", url = url, headers = [], body = Just body } (read decoder)


{-| Decodes an `Answer` into `Ok value` or a structured `Remote.Problem`.
-}
read : Decoder a -> Answer -> Result Remote.Problem a
read decoder answer =
    case answer of
        NoAnswer ->
            Err (Remote.problem Remote.network)

        TimedOut ->
            Err (Remote.problem Remote.timeout)

        BadUrl url ->
            Err
                (Remote.problem Remote.unknown
                    |> Remote.withCode "badUrl"
                    |> Remote.withDetail ("Invalid URL: " ++ url)
                )

        Answered status text ->
            if status >= 200 && status < 300 then
                Decode.decodeString decoder
                    (if String.isEmpty (String.trim text) then
                        "null"

                     else
                        text
                    )
                    |> Result.mapError
                        (\_ ->
                            Remote.problem Remote.unknown
                                |> Remote.withCode undecodable
                                |> Remote.withBody (bodyOf text)
                        )

            else
                Err (refusal status text)


undecodable : String
undecodable =
    "decode"


bodyOf : String -> Encode.Value
bodyOf text =
    Decode.decodeString Decode.value text |> Result.withDefault Encode.null


type alias RefusalBody =
    { code : String
    , message : Maybe String
    , fields : Dict String String
    }


decodeRefusal : Encode.Value -> RefusalBody
decodeRefusal value =
    let
        decoder =
            Decode.map3 RefusalBody
                (Decode.oneOf [ Decode.field "code" Decode.string, Decode.succeed "" ])
                (Decode.oneOf
                    [ Decode.field "message" (Decode.nullable Decode.string)
                        |> Decode.map (Maybe.andThen nonBlank)
                    , Decode.succeed Nothing
                    ]
                )
                (Decode.oneOf
                    [ Decode.field "fields" (Decode.dict (Decode.oneOf [ Decode.map Just Decode.string, Decode.succeed Nothing ]))
                        |> Decode.map justValues
                    , Decode.succeed Dict.empty
                    ]
                )
    in
    Decode.decodeValue decoder value
        |> Result.withDefault { code = "", message = Nothing, fields = Dict.empty }


nonBlank : String -> Maybe String
nonBlank text =
    if isWritten text then
        Just text

    else
        Nothing


refusal : Int -> String -> Remote.Problem
refusal status text =
    let
        body =
            bodyOf text

        parsed =
            decodeRefusal body

        problem =
            Remote.problem (kindOf status) |> Remote.withBody body

        keyProblem =
            String.startsWith "idempotencyKey" parsed.code

        fieldTexts =
            if keyProblem then
                []

            else
                Dict.values parsed.fields |> List.filter isWritten |> distinct

        ofFields =
            if List.isEmpty fieldTexts then
                Nothing

            else
                Just (String.join " " fieldTexts)

        detail =
            if status == 422 then
                firstOf ofFields parsed.message

            else
                firstOf parsed.message ofFields

        drawnCode =
            if status >= 500 && status < 600 then
                if isWritten parsed.code then
                    Just parsed.code

                else
                    Just (String.fromInt status)

            else if kindOf status == Remote.unknown && status /= 0 then
                Just (String.fromInt status)

            else
                Nothing
    in
    problem
        |> with Remote.withDetail detail
        |> with Remote.withCode drawnCode


firstOf : Maybe a -> Maybe a -> Maybe a
firstOf first second =
    case first of
        Just _ ->
            first

        Nothing ->
            second


with : (String -> Remote.Problem -> Remote.Problem) -> Maybe String -> Remote.Problem -> Remote.Problem
with set maybeText problem =
    case maybeText of
        Just text ->
            set text problem

        Nothing ->
            problem


kindOf : Int -> Remote.Kind
kindOf status =
    case status of
        400 ->
            Remote.validation

        401 ->
            Remote.unauthorized

        403 ->
            Remote.forbidden

        404 ->
            Remote.notFound

        409 ->
            Remote.conflict

        413 ->
            Remote.validation

        415 ->
            Remote.validation

        422 ->
            Remote.validation

        429 ->
            Remote.tooManyRequests

        _ ->
            if status >= 500 && status < 600 then
                Remote.server

            else
                Remote.unknown


isWritten : String -> Bool
isWritten text =
    not (String.isEmpty (String.trim text))


distinct : List String -> List String
distinct texts =
    List.foldl
        (\text kept ->
            if List.member text kept then
                kept

            else
                text :: kept
        )
        []
        texts
        |> List.reverse



-- WRITES


{-| Tracks open idempotent writes (one per method and address) and a monotonic counter
for generating unique `Idempotency-Key` values.
-}
type Keys
    = Keys { seed : String, count : Int, open : Dict String { body : String, key : String } }


{-| Creates empty `Keys` seeded with a unique per-visit string (1 to 80 characters).
An empty or oversized seed yields empty keys so the server rejects accidental misuse.
-}
keys : String -> Keys
keys seed =
    let
        trimmed =
            String.trim seed
    in
    Keys
        { seed =
            if String.length trimmed > 80 then
                ""

            else
                trimmed
        , count = 0
        , open = Dict.empty
        }


{-| Drops all open idempotency entries while keeping the seed and counter intact,
so subsequent writes generate brand-new keys that never collide with earlier ones.
-}
clearOpen : Keys -> Keys
clearOpen (Keys state) =
    Keys { state | open = Dict.empty }


{-| Prepares an idempotent `POST`, `PUT`, `PATCH`, or `DELETE` request.
Repeating the same body to the same method and URL while that write is still open
reuses its `Idempotency-Key`; any other body mints a new key.
-}
write :
    { method : String, url : String, body : Maybe Encode.Value }
    -> Decoder a
    -> Keys
    -> ( Keys, Request (Reply a) )
write options decoder ((Keys state) as current) =
    let
        address =
            options.method ++ " " ++ options.url

        encodedBody =
            options.body |> Maybe.map (Encode.encode 0) |> Maybe.withDefault ""

        ( next, key ) =
            case Dict.get address state.open |> Maybe.andThen (sameBody encodedBody) of
                Just existingKey ->
                    ( current, existingKey )

                Nothing ->
                    let
                        ( Keys counted, fresh ) =
                            newKey current
                    in
                    ( Keys { counted | open = Dict.insert address { body = encodedBody, key = fresh } counted.open }, fresh )
    in
    ( next
    , custom
        { method = options.method
        , url = options.url
        , headers = [ ( "Idempotency-Key", key ) ]
        , body = options.body
        }
        (\answer -> Reply { address = address, key = key, result = read decoder answer })
    )


{-| Like `write`, but always mints a brand-new `Idempotency-Key` without modifying or
erasing any unrelated open `write` on the same address.
-}
writeAnew :
    { method : String, url : String, body : Maybe Encode.Value }
    -> Decoder a
    -> Keys
    -> ( Keys, Request (Reply a) )
writeAnew options decoder current =
    let
        address =
            options.method ++ " " ++ options.url

        ( next, key ) =
            newKey current
    in
    ( next
    , custom
        { method = options.method
        , url = options.url
        , headers = [ ( "Idempotency-Key", key ) ]
        , body = options.body
        }
        (\answer -> Reply { address = address, key = key, result = read decoder answer })
    )


sameBody : String -> { body : String, key : String } -> Maybe String
sameBody body open =
    if open.body == body then
        Just open.key

    else
        Nothing


{-| The reply to an idempotent write, decoded as plain data for messages.
-}
type Reply a
    = Reply { address : String, key : String, result : Result Remote.Problem a }


{-| Extracts the `Result` from a `Reply` and releases its open key when completed
(`Ok`, `"alreadyDone"`, or `"idempotencyKeyReused"`).
-}
settle : Reply a -> Keys -> ( Keys, Result Remote.Problem a )
settle (Reply reply) ((Keys state) as current) =
    let
        isOpen =
            Dict.get reply.address state.open |> Maybe.map .key |> (==) (Just reply.key)

        isDone =
            case reply.result of
                Ok _ ->
                    True

                Err problem ->
                    List.member (code problem) [ "alreadyDone", "idempotencyKeyReused" ]
    in
    ( if isOpen && isDone then
        Keys { state | open = Dict.remove reply.address state.open }

      else
        current
    , reply.result
    )


{-| Inspects the `Result` of a `Reply` without modifying `Keys`.
-}
result : Reply a -> Result Remote.Problem a
result (Reply reply) =
    reply.result


{-| Generates a standalone `Idempotency-Key` (for uploads or offline queues).
-}
newKey : Keys -> ( Keys, String )
newKey (Keys state) =
    let
        count =
            state.count + 1
    in
    ( Keys { state | count = count }
    , if state.seed == "" then
        ""

      else
        state.seed ++ "-" ++ String.fromInt count
    )


{-| Derives a separate `Keys` namespace for a dialog or drawer without colliding
with keys generated by the parent `Keys`.
-}
newKeys : Keys -> ( Keys, Keys )
newKeys current =
    let
        seedOf name =
            if name == "" then
                ""

            else
                name ++ "-k"
    in
    newKey current |> Tuple.mapSecond (seedOf >> keys)



-- PROBLEMS


{-| Maps a server refusal into a `Klar.Form.Submission.Error`.
Field-level errors (ignoring blank strings) become `Submission.Rejected`; validation
and `badCredentials` messages become a form-level rejection; conflicts and
idempotency key errors stay `Submission.Failed`.
-}
submissionError : Remote.Problem -> Submission.Error
submissionError problem =
    if isKeyProblem problem || code problem == "conflict" then
        Submission.Failed problem

    else
        case fields problem |> Dict.filter (\_ text -> isWritten text) |> Dict.toList of
            [] ->
                case message problem of
                    Just text ->
                        if Remote.kind problem == Remote.validation || code problem == "badCredentials" then
                            Submission.Rejected [ { field = "", message = text } ]

                        else
                            Submission.Failed problem

                    Nothing ->
                        Submission.Failed problem

            named ->
                Submission.Rejected (List.map (\( field, text ) -> { field = field, message = text }) named)


{-| Returns `True` for a 401 refusal that is not a wrong-password (`badCredentials`) error.
-}
sessionEnded : Remote.Problem -> Bool
sessionEnded problem =
    Remote.kind problem == Remote.unauthorized && code problem /= "badCredentials"


{-| Returns the server's machine-readable `code` from a refusal body, or `""` if absent.
-}
code : Remote.Problem -> String
code problem =
    ofRefusal "code" Decode.string problem |> Maybe.withDefault ""


{-| Returns the per-field error messages from a refusal body.
-}
fields : Remote.Problem -> Dict String String
fields problem =
    ofRefusal "fields" (Decode.dict (Decode.oneOf [ Decode.map Just Decode.string, Decode.succeed Nothing ])) problem
        |> Maybe.map justValues
        |> Maybe.withDefault Dict.empty


message : Remote.Problem -> Maybe String
message problem =
    ofRefusal "message" Decode.string problem |> Maybe.andThen nonBlank


ofRefusal : String -> Decoder a -> Remote.Problem -> Maybe a
ofRefusal name decoder problem =
    if Remote.kind problem == Remote.unknown && Remote.code problem == Just undecodable then
        Nothing

    else
        Remote.extension name decoder problem


isKeyProblem : Remote.Problem -> Bool
isKeyProblem problem =
    String.startsWith "idempotencyKey" (code problem)


justValues : Dict String (Maybe String) -> Dict String String
justValues values =
    Dict.foldl
        (\name value kept ->
            case value of
                Just text ->
                    Dict.insert name text kept

                Nothing ->
                    kept
        )
        Dict.empty
        values



-- LISTS


{-| Encodes `ServerList.Request` pagination, search/sort, rule filters, and extra
parameters into deduplicated, trimmed query parameters compatible with `klar-go`.
-}
listParams : (Rule -> List Url.Builder.QueryParameter) -> ServerList.Request -> List Url.Builder.QueryParameter
listParams toParams request =
    let
        base =
            [ Url.Builder.int "page" request.query.page
            , Url.Builder.int "pageSize" request.query.pageSize
            ]
                ++ queryParams request.query
                ++ toParams request.rule

        baseKeys =
            List.map queryKeyOf base

        extras =
            request.params
                |> List.filterMap
                    (\( name, value ) ->
                        let
                            cleanName =
                                String.trim name

                            cleanValue =
                                String.trim value
                        in
                        if cleanName == "" || cleanValue == "" || List.member cleanName baseKeys then
                            Nothing

                        else
                            Just (Url.Builder.string cleanName cleanValue)
                    )
    in
    dedupParams (base ++ extras)


queryKeyOf : Url.Builder.QueryParameter -> String
queryKeyOf param =
    case String.split "=" (String.dropLeft 1 (Url.Builder.toQuery [ param ])) of
        first :: _ ->
            first

        [] ->
            ""


dedupParams : List Url.Builder.QueryParameter -> List Url.Builder.QueryParameter
dedupParams params =
    let
        step param ( seen, acc ) =
            let
                pair =
                    Url.Builder.toQuery [ param ]
            in
            if pair /= "" && List.member pair seen then
                ( seen, acc )

            else
                ( pair :: seen, param :: acc )
    in
    List.foldl step ( [], [] ) params
        |> Tuple.second
        |> List.reverse


{-| Encodes table search (`q`) and primary sort (`sort`, `dir`) into query parameters.
-}
queryParams : Table.Query -> List Url.Builder.QueryParameter
queryParams tableQuery =
    let
        search =
            String.trim tableQuery.search
    in
    (if search == "" then
        []

     else
        [ Url.Builder.string "q" search ]
    )
        ++ (case tableQuery.sort of
                ( column, direction ) :: _ ->
                    [ Url.Builder.string "sort" (Table.columnName column)
                    , Url.Builder.string "dir"
                        (case direction of
                            Table.Ascending ->
                                "asc"

                            Table.Descending ->
                                "desc"
                        )
                    ]

                [] ->
                    []
           )


{-| Decodes a paged list response `{ "items": [...], "total": 120 }` (where `total`
may be missing or `null`).
-}
pageDecoder : Decoder row -> Decoder (ServerList.Answer row)
pageDecoder row =
    Decode.map2 ServerList.Answer
        (Decode.field "items" (Decode.list row))
        (optional "total" Decode.int)


optional : String -> Decoder a -> Decoder (Maybe a)
optional name decoder =
    Decode.maybe (Decode.field name Decode.value)
        |> Decode.andThen
            (\present ->
                case present of
                    Just _ ->
                        Decode.field name (Decode.nullable decoder)

                    Nothing ->
                        Decode.succeed Nothing
            )



-- PREFERENCES


{-| Persists user preferences (`PUT /api/preferences`).
-}
savePreferences : Settings -> Keys -> ( Keys, Request (Reply ()) )
savePreferences settings =
    writeAnew
        { method = "PUT"
        , url = "/api/preferences"
        , body = Just (Settings.encodePreferences settings)
        }
        (Decode.succeed ())



-- SAVED VIEWS


{-| Fetches saved views for a list (`GET /api/saved-views/<list>`) and merges them
with the built-in views.
-}
views : String -> List SavedView -> Request (Result Remote.Problem (List SavedView))
views list builtIn =
    get (viewsUrl list)
        (Decode.map2 (mergeViews builtIn)
            (Decode.field "views" (Decode.nullable (Decode.list SavedViews.decoder)))
            (optional "default" Decode.string)
        )


viewsUrl : String -> String
viewsUrl list =
    Url.Builder.absolute [ "api", "saved-views", list ] []


mergeViews : List SavedView -> Maybe (List SavedView) -> Maybe String -> List SavedView
mergeViews builtIn stored default =
    let
        locked =
            List.filter .isLocked builtIn

        chosen =
            default |> Maybe.andThen (lockedDefault locked)

        noDefault =
            List.map (\saved -> { saved | isDefault = False })
    in
    case ( stored, chosen ) of
        ( Nothing, Nothing ) ->
            locked ++ List.filter (not << .isLocked) builtIn

        ( Nothing, Just name ) ->
            (locked ++ List.filter (not << .isLocked) builtIn)
                |> List.map (\saved -> { saved | isDefault = saved.isLocked && saved.name == name })

        ( Just own, Nothing ) ->
            noDefault locked ++ ownViews locked own

        ( Just own, Just name ) ->
            List.map (\saved -> { saved | isDefault = saved.name == name }) locked
                ++ noDefault (ownViews locked own)


lockedDefault : List SavedView -> String -> Maybe String
lockedDefault locked default =
    let
        first pred =
            locked |> List.filter pred |> List.head |> Maybe.map .name
    in
    case first (\saved -> saved.key == Just default) of
        Just name ->
            Just name

        Nothing ->
            first (\saved -> saved.name == default)


ownViews : List SavedView -> List SavedView -> List SavedView
ownViews locked own =
    let
        reserved =
            List.map (.name >> nameKey) own

        step saved ( taken, kept ) =
            let
                name =
                    if List.member (nameKey saved.name) taken then
                        freeName 2 (String.trim saved.name) (taken ++ reserved)

                    else
                        saved.name
            in
            ( nameKey name :: taken, { saved | name = name, isLocked = False } :: kept )
    in
    List.foldl step ( List.map (.name >> nameKey) locked, [] ) own
        |> Tuple.second
        |> List.reverse


freeName : Int -> String -> List String -> String
freeName number name taken =
    let
        candidate =
            name ++ " (" ++ String.fromInt number ++ ")"
    in
    if List.member (nameKey candidate) taken then
        freeName (number + 1) name taken

    else
        candidate


nameKey : String -> String
nameKey name =
    String.toLower (String.trim name)


{-| Stores saved views for a list (`PUT /api/saved-views/<list>`). Locked built-in views
are omitted from the saved array, while a locked default is stored by key or name.
-}
saveViews : String -> List SavedView -> Keys -> ( Keys, Request (Reply ()) )
saveViews list all =
    let
        ( locked, own ) =
            List.partition .isLocked all

        default =
            locked
                |> List.filter .isDefault
                |> List.head
                |> Maybe.map (\saved -> Encode.string (Maybe.withDefault saved.name saved.key))
                |> Maybe.withDefault Encode.null
    in
    writeAnew
        { method = "PUT"
        , url = viewsUrl list
        , body =
            Just
                (Encode.object
                    [ ( "views", Encode.list SavedViews.encode own )
                    , ( "default", default )
                    ]
                )
        }
        (Decode.succeed ())



-- NOTIFICATIONS


{-| A single server notification.
-}
type alias Notification =
    { id : Int
    , at : Time.Posix
    , kind : String
    , params : Dict String String
    , entity : String
    , entityId : Int
    , unread : Bool
    }


{-| The user's notification inbox: newest notices plus the total unread count.
-}
type alias Inbox =
    { items : List Notification
    , unread : Int
    }


{-| Fetches the user's inbox (`GET /api/notifications`).
-}
inbox : Request (Result Remote.Problem Inbox)
inbox =
    get "/api/notifications" inboxDecoder


{-| Marks the given notification IDs as read and returns the updated inbox.
-}
markRead : List Int -> Keys -> ( Keys, Request (Reply Inbox) )
markRead =
    mark "/api/notifications/read"


{-| Dismisses the given notification IDs (also marking them read) and returns the updated inbox.
-}
dismiss : List Int -> Keys -> ( Keys, Request (Reply Inbox) )
dismiss =
    mark "/api/notifications/dismiss"


mark : String -> List Int -> Keys -> ( Keys, Request (Reply Inbox) )
mark url ids =
    writeAnew
        { method = "POST"
        , url = url
        , body = Just (Encode.object [ ( "ids", Encode.list Encode.int ids ) ])
        }
        inboxDecoder


inboxDecoder : Decoder Inbox
inboxDecoder =
    Decode.map2 Inbox
        (Decode.field "items" (Decode.list notificationDecoder))
        (Decode.field "unread" Decode.int)


notificationDecoder : Decoder Notification
notificationDecoder =
    Decode.map7 Notification
        (Decode.field "id" Decode.int)
        (Decode.field "at" (Decode.map Time.millisToPosix Decode.int))
        (Decode.field "kind" Decode.string)
        (Decode.field "params" (Decode.map justValues (Decode.dict paramDecoder)))
        (Decode.field "entity" Decode.string)
        (Decode.field "entityId" Decode.int)
        (Decode.field "unread" Decode.bool)


paramDecoder : Decoder (Maybe String)
paramDecoder =
    Decode.oneOf
        [ Decode.map Just Decode.string
        , Decode.map (String.fromFloat >> Just) Decode.float
        , Decode.map
            (\yes ->
                Just
                    (if yes then
                        "true"

                     else
                        "false"
                    )
            )
            Decode.bool
        , Decode.succeed Nothing
        ]
