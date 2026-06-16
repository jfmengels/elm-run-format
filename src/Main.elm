module Main exposing (Msg, main)

import Array exposing (Array)
import Capabilities exposing (Console, Stdin)
import Cli exposing (Env)
import Cli.Option as Option
import Cli.OptionsParser as OptionsParser exposing (with)
import Cli.OptionsParser.BuilderState as BuilderState
import Cli.Program as Program
import Dict exposing (Dict)
import ElmSyntaxParserLenient
import ElmSyntaxPrint
import Fs exposing (FileSystem, FsError(..))
import Fs.Error
import Fs.Location as Location exposing (Dir)
import Fs.Path as Path
import Fs.Walk as Walk
import Json.Decode as Decode exposing (Decoder)
import Stdin
import Task exposing (Task)


type Msg
    = Done Bool


type alias Path =
    String


type alias Options =
    { output : Maybe String
    , validate : Bool
    , readFromStdin : Bool
    , restArgs : List String
    }


programConfig : Program.Config Options
programConfig =
    Program.config
        |> Program.add optionsParser


optionsParser : OptionsParser.OptionsParser Options BuilderState.NoMoreOptions
optionsParser =
    OptionsParser.build Options
        |> with (Option.optionalKeywordArg "output")
        |> with (Option.flag "validate")
        |> with (Option.flag "stdin")
        |> OptionsParser.withRestArgs
            (Option.restArgs "rest args")


init : Env -> Cmd { exitCode : Int }
init env =
    case Fs.require env of
        Err _ ->
            Cli.println env.stderr (helpText env.programName)

        Ok fs ->
            case Program.run programConfig ("" :: "" :: env.args) "1.0.0" Program.WithoutColor of
                Program.SystemMessage exit message ->
                    Cmd.batch
                        [ Cli.println env.stdout message
                        , case exit of
                            Program.Success ->
                                Cli.exit 0

                            Program.Failure ->
                                Cli.exit 1
                        ]

                Program.CustomMatch options ->
                    case figureInputsAndOutput env.stdin options of
                        Err error ->
                            Cli.println env.stderr error

                        Ok inputsAndOutput ->
                            reformatInputs env.stdout fs env.env inputsAndOutput
                                |> Task.perform
                                    (\successes ->
                                        if List.all identity successes then
                                            { exitCode = 0 }

                                        else
                                            { exitCode = 1 }
                                    )


reformatInputs : Console -> FileSystem -> Dict String String -> InputsAndOutput -> Task x (List Bool)
reformatInputs stdout fs env inputsAndOutput =
    case inputsAndOutput of
        MultipleInputs options ->
            reformatMultipleInputs stdout fs options

        SingleInput { input, output } ->
            case input of
                FromPath filePath ->
                    Fs.readTextFile fs (Location.file filePath)
                        |> Task.andThen
                            (\source ->
                                case output of
                                    Just outputPath ->
                                        Fs.createDirectory fs (Location.dir (pathDirname outputPath))
                                            |> Task.andThen (\() -> parseAndWrite stdout fs (Location.file outputPath) source)

                                    Nothing ->
                                        parseAndWrite stdout fs (Location.file filePath) source
                            )
                        |> Task.map List.singleton
                        |> Task.onError (\_ -> Task.succeed [ False ])

                FromStdin stdin ->
                    Stdin.readAll stdin
                        |> Task.map parseAndFormat
                        |> Task.andThen
                            (\maybeSource ->
                                case maybeSource of
                                    Nothing ->
                                        Task.succeed False

                                    Just source ->
                                        case output of
                                            Nothing ->
                                                Cli.printlnTask stdout source
                                                    |> Task.map (\_ -> True)
                                                    |> Task.mapError never

                                            Just outputFile ->
                                                writeFile stdout fs (Location.file outputFile) source
                            )
                        |> Task.onError (\_ -> Task.succeed False)
                        |> Task.map List.singleton

        FindElmJson validate ->
            findElmJson fs env
                |> Task.andThen
                    (\elmJsonPath ->
                        Fs.readTextFile fs (Location.file elmJsonPath)
                            |> Task.andThen
                                (\elmJson ->
                                    case Decode.decodeString (jsonDecoder elmJsonPath) elmJson of
                                        Ok sourceDirectories ->
                                            let
                                                projectRootPath : Path
                                                projectRootPath =
                                                    pathDirname elmJsonPath
                                            in
                                            reformatMultipleInputs stdout
                                                fs
                                                { validate = validate
                                                , paths =
                                                    ("tests" :: sourceDirectories)
                                                        |> List.map (\path -> pathJoin projectRootPath path)
                                                }

                                        Err err ->
                                            -- TODO Print error?
                                            Task.succeed [ False ]
                                )
                    )
                |> Task.onError (\_ -> Task.succeed [ False ])


findElmJson : FileSystem -> Dict String String -> Task FsError Path
findElmJson fs env =
    getCwd fs env
        |> Task.andThen
            (\cwd ->
                -- TODO Use `\` for Windows Support?
                String.split "/" cwd
                    |> Array.fromList
                    |> findNearestElmJson fs
                    |> Task.map (\elmJsonPath -> relativeTo cwd elmJsonPath)
            )


getCwd : FileSystem -> Dict String String -> Task FsError Path
getCwd fs env =
    -- TODO Replace this by the following when fixed.
    -- Fs.toSandboxRel fs path "."
    case Dict.get "PWD" env of
        Just path ->
            Task.succeed path

        Nothing ->
            Task.fail (FsError Fs.Error.ENOENT (Path.fromString "."))


findNearestElmJson : FileSystem -> Array String -> Task FsError Path
findNearestElmJson fs pathSegments =
    if Array.isEmpty pathSegments then
        Task.fail (FsError Fs.Error.ENOENT (Path.fromString "."))

    else
        let
            path : String
            path =
                Array.push "elm.json" pathSegments |> Array.toList |> String.join "/"
        in
        Fs.stat fs (Location.fromFile (Location.file path))
            |> Task.map (\_ -> path)
            |> Task.onError
                (\_ ->
                    findNearestElmJson fs (Array.slice 0 -1 pathSegments)
                )


jsonDecoder : Path -> Decoder (List Path)
jsonDecoder filePath =
    Decode.field "type" Decode.string
        |> Decode.andThen
            (\type_ ->
                case type_ of
                    "application" ->
                        Decode.field "source-directories" (Decode.list Decode.string)

                    "package" ->
                        Decode.succeed [ "src" ]

                    _ ->
                        Decode.fail ("Unknown elm.json type: " ++ type_ ++ " in " ++ filePath)
            )


reformatMultipleInputs : Console -> FileSystem -> { validate : Bool, paths : List Path } -> Task x (List Bool)
reformatMultipleInputs stdout fs { validate, paths } =
    paths
        |> List.map
            (\path ->
                if String.endsWith ".elm" path then
                    reformatFile stdout fs validate (Location.file path)
                        |> Task.map List.singleton

                else
                    findAllElmFiles stdout fs validate (Location.dir path)
            )
        |> Task.sequence
        |> Task.map List.concat


findAllElmFiles : Console -> FileSystem -> Bool -> Dir -> Task x (List Bool)
findAllElmFiles stdout fs validate dir =
    Walk.foldM fs
        dir
        { maxDepth = -1
        , batchSize = 256
        , kind = Fs.File
        , pattern = Just "*.elm"
        }
        (\entry results ->
            case Location.toFile entry.location of
                Just file_ ->
                    reformatFile stdout fs validate file_
                        |> Task.map
                            (\result ->
                                Walk.Continue (result :: results)
                            )

                Nothing ->
                    Task.succeed (Walk.Continue results)
        )
        []
        |> Task.map .result
        |> Task.onError (\_ -> Task.succeed [])


type InputsAndOutput
    = SingleInput { input : Input, output : Maybe Path }
    | MultipleInputs { validate : Bool, paths : List Path }
    | FindElmJson Bool


type Input
    = FromStdin Stdin
    | FromPath Path


figureInputsAndOutput : Maybe Stdin -> Options -> Result String InputsAndOutput
figureInputsAndOutput maybeStdin options =
    case options.output of
        Just _ ->
            if options.validate then
                Err "Cannot use --output and --validate together"

            else
                let
                    input : Result String Input
                    input =
                        if options.readFromStdin then
                            case maybeStdin of
                                Just stdin ->
                                    Ok (FromStdin stdin)

                                Nothing ->
                                    Err "Missing stdin permission"

                        else
                            case options.restArgs of
                                [ path ] ->
                                    Ok (FromPath path)

                                [] ->
                                    Err "Missing input file"

                                _ ->
                                    Err "Too many input files"
                in
                Result.map
                    (\input_ ->
                        SingleInput { input = input_, output = options.output }
                    )
                    input

        Nothing ->
            if List.isEmpty options.restArgs then
                Ok (FindElmJson options.validate)

            else
                Ok (MultipleInputs { validate = options.validate, paths = options.restArgs })


pathJoin : Path -> Path -> Path
pathJoin a b =
    -- TODO Use utilities provided by elm-run
    a ++ "/" ++ b


pathDirname : Path -> Path
pathDirname path =
    -- TODO Use utilities provided by elm-run
    case List.reverse (String.split "/" path) of
        [] ->
            ""

        [ _ ] ->
            "."

        _ :: rest ->
            String.join "/" (List.reverse rest)


relativeTo : Path -> Path -> Path
relativeTo basePath targetPath =
    relativeToHelp (String.split "/" basePath) (String.split "/" targetPath)


relativeToHelp : List String -> List String -> Path
relativeToHelp basePath targetPath =
    case ( basePath, targetPath ) of
        ( [], _ ) ->
            String.join "/" targetPath

        ( _, [] ) ->
            List.map (\_ -> "..") basePath |> String.join "/"

        ( base :: baseRest, target :: targetRest ) ->
            if base == target then
                relativeToHelp baseRest targetRest

            else
                (List.map (\_ -> "..") basePath ++ targetPath)
                    |> String.join "/"


reformatFile : Console -> FileSystem -> Bool -> Location.File -> Task x Bool
reformatFile stdout fs validate filePath =
    Fs.readTextFile fs filePath
        |> Task.andThen
            (\source ->
                case parseAndFormat source of
                    Just newSource ->
                        if validate then
                            if source == newSource then
                                Task.succeed True

                            else
                                -- TODO Print error
                                -- Cli.println ("File is not formatted: " ++ filePath)
                                Task.succeed False

                        else
                            writeFile stdout fs filePath newSource

                    Nothing ->
                        -- TODO Print error
                        -- Cli.println ("Could not parse " ++ filePath)
                        Task.succeed False
            )
        |> Task.onError (\_ -> Task.succeed False)


parseAndWrite : Console -> FileSystem -> Location.File -> String -> Task x Bool
parseAndWrite stdout fs filePath source =
    case parseAndFormat source of
        Just newSource ->
            writeFile stdout fs filePath newSource

        Nothing ->
            -- TODO Print error
            -- Cli.println ("Could not parse " ++ filePath)
            Task.succeed False


writeFile : Console -> FileSystem -> Location.File -> String -> Task x Bool
writeFile stdout fs filePath source =
    Fs.writeTextFile fs filePath source
        |> Task.andThen
            (\_ ->
                Cli.printlnTask stdout ("Reformatted: " ++ Location.display (Location.fromFile filePath))
                    |> Task.map (\_ -> True)
                    |> Task.onError (\_ -> Task.succeed False)
            )
        |> Task.onError (Debug.toString >> (++) "----" >> (++) (Debug.toString filePath) >> Debug.todo)


parseAndFormat : String -> Maybe String
parseAndFormat source =
    ElmSyntaxParserLenient.run ElmSyntaxParserLenient.module_ source
        |> Maybe.map
            (\ast ->
                ast
                    |> ElmSyntaxPrint.module_
                    |> ElmSyntaxPrint.toString
            )


update : Msg -> Cmd Msg
update (Done success) =
    Cli.exit
        (if success then
            0

         else
            1
        )


helpText : String -> String
helpText progname =
    String.join "\n"
        [ "Usage: run --allow-fs-ro " ++ progname
        , ""
        , "This example demonstrates how to read a file in a CLI program."
        , "To run it, you need to allow read-only file system access with the `--allow-fs-ro` flag."
        ]


main : Cli.Program () { exitCode : Int }
main =
    Cli.program
        { init = \env -> ( (), init env )
        , update = \{ exitCode } () -> ( (), Cli.exit exitCode )
        , subscriptions = always Sub.none
        }
