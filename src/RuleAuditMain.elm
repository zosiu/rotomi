port module RuleAuditMain exposing (main)

{-| Worker for scripts/rules-audit.js: card list in, report text out. -}

import Platform
import Json.Encode as Encode
import RuleAudit


port done : { report : String, effects : Encode.Value, positions : Encode.Value } -> Cmd msg


main : Platform.Program RuleAudit.Input () Never
main =
    Platform.worker
        { init = \input -> ( (), done { report = RuleAudit.render (RuleAudit.audit input), effects = RuleAudit.effectsJson input, positions = Encode.list RuleAudit.positionsJson input.fixtures } )
        , update = \_ model -> ( model, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
