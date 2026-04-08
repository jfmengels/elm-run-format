module Main exposing (main)

import Capabilities exposing (Console)
import Cli exposing (Env)
import Cli.Option as Option
import Cli.OptionsParser as OptionsParser exposing (with)
import Cli.OptionsParser.BuilderState as BuilderState
import Cli.Program as Program
import ElmSyntaxParserLenient
import ElmSyntaxPrint
import Fs exposing (FileSystem, FsError(..))
import Set
import Task exposing (Task)


type WrapperModel
    = Done
    | Running Model


type alias Model =
    { stdout : Console
    , fs : FileSystem
    }


type Msg
    = FileWasReformatted Bool


type alias Path =
    String


type alias CliOptions =
    { output : Maybe String
    , validate : Bool
    , readFromStdin : Bool
    , restArgs : List String
    }


programConfig : Program.Config CliOptions
programConfig =
    Program.config
        |> Program.add optionsParser


optionsParser : OptionsParser.OptionsParser CliOptions BuilderState.NoMoreOptions
optionsParser =
    OptionsParser.build CliOptions
        |> with (Option.optionalKeywordArg "output")
        |> with (Option.flag "validate")
        |> with (Option.flag "stdin")
        |> OptionsParser.withRestArgs
            (Option.restArgs "rest args")


init : Env -> ( WrapperModel, Cmd Msg )
init env =
    case Fs.require env of
        Err _ ->
            ( Done, Cli.println env.stderr (helpText env.programName) )

        Ok fs ->
            case Program.run programConfig ("" :: "" :: env.args) "1.0.0" Program.WithoutColor of
                Program.SystemMessage exit message ->
                    ( Done
                    , Cmd.batch
                        [ Cli.println env.stdout message
                        , case exit of
                            Program.Success ->
                                Cli.exit 0

                            Program.Failure ->
                                Cli.exit 1
                        ]
                    )

                Program.CustomMatch options ->
                    case figureInputsAndOutput options of
                        Err error ->
                            ( Done, Cli.println env.stderr error )

                        Ok inputsAndOutput ->
                            ( Running
                                { stdout = env.stdout
                                , fs = fs
                                }
                            , reformatInputs fs inputsAndOutput
                                |> Task.perform (\successes -> FileWasReformatted (List.all identity successes))
                            )


reformatInputs : FileSystem -> InputsAndOutput -> Task x (List Bool)
reformatInputs fs inputsAndOutput =
    case inputsAndOutput of
        MultipleInputs paths ->
            paths
                |> List.map
                    (\path ->
                        if String.endsWith ".elm" path then
                            Task.succeed [ path ]

                        else
                            findAllElmFiles fs path
                    )
                |> Task.sequence
                |> Task.map (List.concat >> Set.fromList >> Set.toList)
                |> Task.andThen
                    (\files ->
                        files
                            |> List.map (\file -> reformatFile fs file)
                            |> Task.sequence
                    )

        SingleInput record ->
            Debug.todo "Single input"

        FindElmJson ->
            Debug.todo "Find ElmJson"


findAllElmFiles : FileSystem -> String -> Task x (List String)
findAllElmFiles fs dir =
    Fs.walkTree fs dir (Just "*.elm") Fs.Any
        -- TODO Remove String.dropLeft when Fs.walkTree changes
        |> Task.map (\( paths, _ ) -> List.map (\p -> pathJoin dir (String.dropLeft 2 p)) paths)
        |> Task.onError (\_ -> Task.succeed [])


type InputsAndOutput
    = SingleInput { input : Input, output : Maybe Path }
    | MultipleInputs (List Path)
    | FindElmJson


type Input
    = FromStdin
    | FromPath Path


figureInputsAndOutput : CliOptions -> Result String InputsAndOutput
figureInputsAndOutput options =
    case options.output of
        Just _ ->
            let
                input : Result String Input
                input =
                    if options.readFromStdin then
                        Ok FromStdin

                    else
                        case options.restArgs of
                            [ path ] ->
                                Ok (FromPath path)

                            [] ->
                                Err "Missing input file."
            in
            Result.map
                (\input_ ->
                    SingleInput { input = input_, output = options.output }
                )
                input

        Nothing ->
            if List.isEmpty options.restArgs then
                Ok FindElmJson

            else
                Ok (MultipleInputs options.restArgs)


pathJoin : Path -> Path -> Path
pathJoin a b =
    -- TODO Use utilities provided by elm-run
    a ++ "/" ++ b


reformatFile : FileSystem -> Path -> Task x Bool
reformatFile fs filePath =
    Fs.readTextFile fs filePath
        |> Task.andThen
            (\source ->
                case ElmSyntaxParserLenient.run ElmSyntaxParserLenient.module_ source of
                    Just ast ->
                        ast
                            |> ElmSyntaxPrint.module_
                            |> ElmSyntaxPrint.toString
                            |> Fs.writeTextFile fs filePath
                            -- TODO Print success after write
                            |> Task.map (\_ -> True)

                    Nothing ->
                        -- TODO Print error
                        -- Cli.println ("Could not parse " ++ filePath)
                        Task.succeed False
            )
        |> Task.onError (\_ -> Task.succeed False)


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
update msg _ =
    case msg of
        FileWasReformatted success ->
            Cli.exit
                (if success then
                    0

                 else
                    1
                )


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
