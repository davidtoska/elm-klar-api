# Klar.Api Recipes

Recipes using [Klar.Api](README.md) against a [klar-go](https://github.com/davidtoska/klar-go) backend.
See [HTTP.md](HTTP.md) for the wire protocol.

## 29. A form in a dialog

Modules: `Modal`, `ConfirmDialog`, `Form`, `Form.Submission`, `Form.Layout`, `Api`; `Transport`.

A dialog that sends one action (change the contact, put an order on hold, give a refund) has the same
steps every time: open with a start state, send once, keep the dialog when the answer is lost, close on success,
ask before typed text is thrown away. Write them once, in one module of the application, and give each
dialog a `Config`. Each opening is a wish of its own, so the dialog has its own `Api.Keys`.

```elm
module FormDialog exposing (Config, Model, Msg, close, init, open, update, view)

import Html exposing (Html)
import Klar.Api as Api
import Klar.Button as Button
import Klar.ConfirmDialog as ConfirmDialog
import Klar.Form as Form
import Klar.Form.Layout as FormLayout
import Klar.Form.Submission as Submission
import Klar.Locale as Locale
import Klar.Modal as Modal
import Klar.Overlay exposing (Overlay)
import Klar.Remote as Remote
import Klar.Settings as Settings exposing (Settings)
-- No Transport module needed: use Api.client and Api.send directly.


type alias Model =
    { modal : Modal.State
    , discard : ConfirmDialog.State
    , form : Form.State ()
    , keys : Api.Keys
    , visit : Int
    }


type Msg answer
    = FormMsg Form.Msg
    | ModalMsg Modal.Msg
    | DiscardMsg ConfirmDialog.Msg
    | Send
    | Answered Sent (Api.Reply answer)
    | CloseRequested
    | Discarded


type alias Sent =
    { visit : Int, ticket : Submission.Ticket }


{-| `write` is `Api.write` with everything but the keys.
-}
type alias Config fields values answer =
    { form : Form.Form () fields values
    , write : values -> Api.Keys -> ( Api.Keys, Api.Request (Api.Reply answer) )
    }


{-| The id is a DOM id, unique on the page.
-}
init : String -> Form.Form () fields values -> Model
init id form =
    { modal = Modal.init id
    , discard = ConfirmDialog.init (id ++ "-discard")
    , form = Form.init form
    , keys = Api.keys id
    , visit = 0
    }


{-| `opener` is the id of the button, `focus` the id of the first field (`Form.domId`), and `start`
puts the values in that the form opens with (`identity` for an empty form). `keys` are new ones
of `Api.newKeys` for each opening.
-}
open : { opener : String, focus : String, keys : Api.Keys, start : Form.State () -> Form.State () } -> Form.Form () fields values -> Model -> ( Model, Cmd (Msg answer) )
open { opener, focus, keys, start } form model =
    let
        ( modal, cmd ) =
            Modal.open opener (Modal.setInitialFocus [ focus ] model.modal)
    in
    ( { model | modal = modal, form = Form.markClean (start (Form.init form)), keys = keys, visit = model.visit + 1 }
    , Cmd.map ModalMsg cmd
    )


{-| Closes it at once, also while a request runs: when the page is left. The answer then belongs to no dialog.
-}
close : Model -> ( Model, Cmd (Msg answer) )
close model =
    let
        ( modal, cmd ) =
            Modal.close model.modal

        ( discard, _ ) =
            ConfirmDialog.close model.discard
    in
    -- only the command of the modal is run: it gives focus back to the opener
    ( { model | modal = modal, discard = discard, visit = model.visit + 1 }, Cmd.map ModalMsg cmd )


{-| `answered` is what the server said, once, for the page: the new record, or a 401.
-}
update :
    Settings
    -> Config fields values answer
    -> Msg answer
    -> Model
    -> { dialog : Model, cmd : Cmd (Msg answer), answered : Maybe (Result Remote.Problem answer) }
update settings config msg model =
    let
        only ( dialog, cmd ) =
            { dialog = dialog, cmd = cmd, answered = Nothing }
    in
    case msg of
        FormMsg inner ->
            Form.update config.form inner model.form
                |> Tuple.mapBoth (\form -> { model | form = form }) (Cmd.map FormMsg)
                |> only

        ModalMsg inner ->
            Modal.update inner model.modal
                |> Tuple.mapBoth (\modal -> { model | modal = modal }) (Cmd.map ModalMsg)
                |> only

        DiscardMsg inner ->
            ConfirmDialog.update inner model.discard
                |> Tuple.mapBoth (\discard -> { model | discard = discard }) (Cmd.map DiscardMsg)
                |> only

        Send ->
            let
                attempt =
                    Form.submit (Settings.locale settings) config.form model.form

                next =
                    { model | form = attempt.state }
            in
            case attempt.request of
                Just { ticket, values } ->
                    let
                        ( keys, request ) =
                            config.write values model.keys
                    in
                    only
                        ( { next | keys = keys }
                        , Cmd.batch
                            [ Cmd.map FormMsg attempt.cmd
                            , Transport.send (Settings.locale settings) request (Answered { visit = model.visit, ticket = ticket })
                            ]
                        )

                Nothing ->
                    only ( next, Cmd.map FormMsg attempt.cmd )

        Answered sent reply ->
            let
                ( keys, result ) =
                    Api.settle reply model.keys

                ( form, formCmd ) =
                    Form.finish sent.ticket (result |> Result.map (\_ -> "") |> Result.mapError Api.submissionError) config.form model.form

                ( dialog, cmd ) =
                    if sent.visit /= model.visit then
                        -- it was closed, or closed and opened again: this answer is not for what is on the screen
                        ( model, Cmd.none )

                    else
                        case result of
                            Ok _ ->
                                close { model | form = form, keys = keys }

                            Err _ ->
                                -- the dialog stays, and "Try again" sends the same key
                                ( { model | form = form, keys = keys }, Cmd.map FormMsg formCmd )
            in
            { dialog = dialog, cmd = cmd, answered = Just result }

        CloseRequested ->
            if isSending model then
                only ( model, Cmd.none )

            else if Form.isDirty model.form then
                ConfirmDialog.open (Modal.closeButtonId model.modal) model.discard
                    |> Tuple.mapBoth (\discard -> { model | discard = discard }) (Cmd.map DiscardMsg)
                    |> only

            else
                only (close model)

        Discarded ->
            only (close model)


isSending : Model -> Bool
isSending model =
    Submission.status (Form.submission model.form) == FormLayout.Submitting


{-| The dialog and the question over it, for `AppShell.overlays` (with `Overlay.map`), also while closed.
-}
view :
    Settings
    -> Form.Form () fields values
    -> { title : String, submit : String, fields : Form.View (Msg answer) -> List (Html (Msg answer)) }
    -> Model
    -> List (Overlay (Msg answer))
view settings form texts model =
    let
        pick =
            Locale.pick (Settings.locale settings)

        bound =
            Form.bind (Settings.locale settings) FormMsg form model.form

        sending =
            isSending model
    in
    [ Modal.view ModalMsg
        [ Modal.settings settings
        , Modal.busy sending
        , Modal.onRequestClose CloseRequested
        , Modal.footer
            [ Button.view [ Button.disabled sending, Button.onClick CloseRequested ] (pick { nb = "Avbryt", en = "Cancel" })
            , Button.view [ Button.primary, Button.loading sending, Button.settings settings, Button.onClick Send ] texts.submit
            ]
        ]
        model.modal
        texts.title
        [ FormLayout.view [ FormLayout.onSubmit Send, FormLayout.saving sending, FormLayout.settings settings ]
            (Form.summary bound
                :: texts.fields bound
                ++ [ Submission.view [ FormLayout.onRetry Send, FormLayout.settings settings ] (Form.submission model.form) ]
            )
        ]
    , ConfirmDialog.view DiscardMsg
        [ ConfirmDialog.message (pick { nb = "Det du har skrevet, er ikke lagret.", en = "What you have typed is not saved." })
        , ConfirmDialog.confirmLabel (pick { nb = "Forkast", en = "Discard" })
        , ConfirmDialog.cancelLabel (pick { nb = "Fortsett", en = "Keep editing" })
        , ConfirmDialog.onConfirm Discarded
        , ConfirmDialog.settings settings
        ]
        model.discard
        (pick { nb = "Forkaste endringene?", en = "Discard the changes?" })
    ]
```

A page with one such dialog. The form is an ordinary `Form.Spec`; the `Config` reads the record as it is now
(these two blocks name `FormDialog`, so they are fenced as text; they compile as written in an app that has it):

```text
type alias Customer = { id : String, revision : Int, contact : String }
type alias ContactFields = { contact : Form.Field String }
type alias ContactValues = { contact : String }

type Msg = OpenContact | ContactMsg (FormDialog.Msg Customer)

contactForm : Form.Form () ContactFields ContactValues
contactForm =
    Spec.define "contact" ContactFields ContactValues
        |> Spec.with (Spec.text "Contact" |> Spec.required |> Spec.serverKey "contact")
        |> Spec.build

contactFields : ContactFields
contactFields =
    Form.fields contactForm

contactConfig : Customer -> FormDialog.Config ContactFields ContactValues Customer
contactConfig customer =
    { form = contactForm
    , write =
        \values ->
            Api.write
                { method = "PUT"
                , url = "/api/customers/" ++ customer.id ++ "/contact"
                , body = Just (Encode.object [ ( "revision", Encode.int customer.revision ), ( "contact", Encode.string values.contact ) ])
                }
                customerDecoder
    }
```

```text
-- model: settings, keys : Api.Keys, customer : Customer,
--        contact : FormDialog.Model   (FormDialog.init "contact-dialog" contactForm)
update msg model =
    case msg of
        OpenContact ->
            let
                ( keys, forDialog ) = Api.newKeys model.keys
            in
            FormDialog.open
                { opener = "change-contact"
                , focus = Form.domId contactFields.contact
                , keys = forDialog
                , start = Form.set contactFields.contact model.customer.contact
                }
                contactForm
                model.contact
                |> Tuple.mapBoth (\dialog -> { model | contact = dialog, keys = keys }) (Cmd.map ContactMsg)

        ContactMsg inner ->
            let
                step = FormDialog.update model.settings (contactConfig model.customer) inner model.contact
                next = { model | contact = step.dialog }
            in
            ( case step.answered of
                Just (Ok customer) -> { next | customer = customer }
                _ -> next                 -- Just (Err problem) with Api.sessionEnded problem goes to sign-in here
            , Cmd.map ContactMsg step.cmd )

view model =
    Button.view [ Button.id "change-contact", Button.onClick OpenContact ] "Change contact"

overlays model =                          -- handed to AppShell.overlays
    FormDialog.view model.settings contactForm
        { title = "Change contact", submit = "Save contact", fields = \v -> [ Form.textInput v contactFields.contact [] ] }
        model.contact
        |> List.map (Overlay.map ContactMsg)
```

Traps:

- **A lost answer is not a refusal.** The write may have happened. The dialog stays open with "Try again", which
  sends the same content under the same key, so a klar-go server gives the first answer back.
- **Every opening has new keys.** Who opens "Register a payment" again and types the same amount means a second payment;
  with the keys of the page it would get the answer of the first, and nothing would be written. So the `keys` come from
  `Api.newKeys` at each opening, not from the ticket or a counter of the dialog.
- **Every opening is a new `visit`.** `Form.init` counts its tickets from 1 again, so the late answer to a dialog that was
  closed would match the first ticket of the next one, and close it. The answer still reaches the page (`answered`).
- `Form.markClean` after the start values, or an untouched form asks "Discard the changes?".
- The buttons in the footer stand outside the `<form>`: `Button.onClick Send`, never `Button.submit`. `FormLayout.onSubmit Send`
  is for Enter in a field.
- `Modal.busy` keeps Escape, the backdrop and the X from closing while the request runs; Cancel is disabled by you.
  Only `FormDialog.close` closes then: call it when the page is left.
- An action that takes its own button away ("Approve" is gone when the order is approved): give `opener` the id of
  something that stays, or focus goes to the last element that had it.
- Nobody sees the success text of the form, since the dialog is gone: say it with a `Toast` in the `Just (Ok _)` branch.
- A 409 shows its text and has no "Try again". When the dialog edits a record that others edit too, keep what they wrote:
  [recipe 14](#14-a-save-answered-with-409-keep-the-edits-show-the-servers-version).

Real: `Dialog.elm` in [Harbor](https://github.com/davidtoska/elm-klar-apps/blob/main/apps/harbor/README.md), one such module for six dialogs.
