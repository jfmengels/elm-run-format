module Main exposing (main)

import Cli exposing (Env)
import Elm.Parser as Parser
import Elm.Syntax.File
import Fs exposing (FsError(..))
import Json.Encode as Encode
import Task


type Model
    = Done
    | Running { env : Env }


type Msg
    = FileRead (Result Fs.FsError String)


init : Env -> ( Model, Cmd Msg )
init env =
    case Fs.require env of
        Err _ ->
            ( Done, Cli.println env.stderr (helpText env.programName) )

        Ok fs ->
            ( Running { env = env }
            , Task.attempt FileRead (Fs.readTextFile fs "src/Main.elm")
            )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case ( msg, model ) of
        ( FileRead (Ok source), Running { env } ) ->
            let
                json : String
                json =
                    case Parser.parseToFile source of
                        Ok ast ->
                            ast |> Elm.Syntax.File.encode |> Encode.encode 0

                        Err _ ->
                            "ERROR"
            in
            ( Done
            , Cmd.batch
                [ Cli.println env.stdout json
                , Cli.exit 0
                ]
            )

        ( FileRead (Err err), Running { env } ) ->
            ( Done
            , Cmd.batch
                [ Cli.println env.stderr (errorToString err)
                , Cli.exit 1
                ]
            )

        _ ->
            ( model, Cli.exit 1 )


errorToString : FsError -> String
errorToString fsError =
    case fsError of
        NotFound path ->
            "File not found: " ++ path

        PermissionDenied ->
            "Permission denied"

        IoError msg ->
            "Unknown error: " ++ msg


helpText : String -> String
helpText progname =
    String.join "\n"
        [ "Usage: run --allow-fs-ro " ++ progname
        , ""
        , "This example demonstrates how to read a file in a CLI program."
        , "To run it, you need to allow read-only file system access with the `--allow-fs-ro` flag."
        ]


main : Cli.Program Model Msg
main =
    Cli.program
        { init = init
        , update = update
        , subscriptions = subscriptions
        }


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.none
