module Main exposing (main)

import Cli exposing (Env)
import ElmSyntaxParserLenient
import ElmSyntaxPrint
import Fs exposing (FsError(..))
import Task


type Model
    = Done
    | Running { env : Env }


type Msg
    = FileRead Path (Result Fs.FsError String)


type alias Path =
    String


init : Env -> ( Model, Cmd Msg )
init env =
    case Fs.require env of
        Err _ ->
            ( Done, Cli.println env.stderr (helpText env.programName) )

        Ok fs ->
            let
                filePath : String
                filePath =
                    "src/Main.elm"
            in
            ( Running { env = env }
            , Task.attempt (FileRead filePath) (Fs.readTextFile fs filePath)
            )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case ( msg, model ) of
        ( FileRead filePath (Ok source), Running { env } ) ->
            case ElmSyntaxParserLenient.run ElmSyntaxParserLenient.module_ source of
                Just ast ->
                    ( Done
                    , Cmd.batch
                        [ ast
                            |> ElmSyntaxPrint.module_
                            |> ElmSyntaxPrint.toString
                            |> Cli.println env.stdout
                        , Cli.exit 0
                        ]
                    )

                Nothing ->
                    ( Done
                    , Cmd.batch
                        [ Cli.println env.stderr ("Parsing error for " ++ filePath)
                        , Cli.exit 1
                        ]
                    )

        ( FileRead _ (Err err), Running { env } ) ->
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
