module Main exposing (main)

import Capabilities exposing (Console)
import Cli exposing (Env)
import ElmSyntaxParserLenient
import ElmSyntaxPrint
import Fs exposing (FileSystem, FsError(..))
import Task exposing (Task)


type WrapperModel
    = Done
    | Running Model


type alias Model =
    { stdout : Console
    , fs : FileSystem
    }


type Msg
    = FileWasReformatted Path (Result String ())


type alias Path =
    String


init : Env -> ( WrapperModel, Cmd Msg )
init env =
    case Fs.require env of
        Err _ ->
            ( Done, Cli.println env.stdout (helpText env.programName) )

        Ok fs ->
            let
                filePath : String
                filePath =
                    "src/Main.elm"
            in
            ( Running
                { stdout = env.stdout
                , fs = fs
                }
            , reformatFile fs filePath
                |> Task.attempt (FileWasReformatted filePath)
            )


reformatFile : FileSystem -> String -> Task String ()
reformatFile fs filePath =
    Fs.readTextFile fs filePath
        |> Task.mapError errorToString
        |> Task.andThen
            (\source ->
                case ElmSyntaxParserLenient.run ElmSyntaxParserLenient.module_ source of
                    Just ast ->
                        ast
                            |> ElmSyntaxPrint.module_
                            |> ElmSyntaxPrint.toString
                            |> Fs.writeTextFile fs filePath
                            |> Task.mapError errorToString

                    Nothing ->
                        Task.fail ("Could not parse " ++ filePath)
            )


updateWrapper : Msg -> WrapperModel -> ( WrapperModel, Cmd Msg )
updateWrapper msg wrapperModel =
    case wrapperModel of
        Done ->
            ( wrapperModel, Cmd.none )

        Running model ->
            ( wrapperModel
            , update msg model
            )


update : Msg -> Model -> Cmd Msg
update msg model =
    case msg of
        FileWasReformatted filePath result ->
            case result of
                Ok () ->
                    Cmd.batch
                        [ Cli.println model.stdout (" - " ++ filePath)
                        , Cli.exit 0
                        ]

                Err err ->
                    Cmd.batch
                        [ Cli.println model.stdout err
                        , Cli.exit 1
                        ]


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


main : Cli.Program WrapperModel Msg
main =
    Cli.program
        { init = init
        , update = updateWrapper
        , subscriptions = subscriptions
        }


subscriptions : WrapperModel -> Sub Msg
subscriptions _ =
    Sub.none
