# elm-klar-api

Elm HTTP client and saved-views helper for [klar-go](https://github.com/davidtoska/klar-go) backends, built on [elm-klar](https://github.com/davidtoska/elm-klar) and `elm/http`.

## Modules

- **`Klar.Api`** — Opaque `Request` and `Client`, built-in `elm/http` execution (`send`, `sendMultipart`, `toTask`, `upload`, `uploadFile`), idempotency key tracking (`Keys`, `write`, `writeAnew`, `settle`, `clearOpen`, `newKeys`), structured error mapping (`read`, `submissionError`, `sessionEnded`, `code`, `fields`), list query helpers (`listParams`, `queryParams`, `pageDecoder`), preferences, saved views, and notifications.
- **`Klar.Api.ListViews`** — Pure-Elm saved-views state machine and error banner for `Klar.ServerList` pages, with zero functions in `State` or `Msg`.

## Quick example

```elm
import Klar.Api as Api

client : Api.Client
client =
    Api.client ""
        |> Api.withLocale model.locale
        |> Api.withTimeout 20000

loadOrders : Cmd Msg
loadOrders =
    Api.send client (Api.get "/api/orders" (Api.pageDecoder orderDecoder)) GotOrders
```

## Documentation

- Wire protocol: [HTTP.md](HTTP.md)
- Recipes: [RECIPES.md](RECIPES.md)
- Consumer applications: [elm-klar-apps](https://github.com/davidtoska/elm-klar-apps)

## Local checks

Expects a sibling checkout of `elm-klar` at `../elm-klar`:

```sh
npm ci
npm run check
```

## License

BSD-3-Clause. See [LICENSE](LICENSE).
