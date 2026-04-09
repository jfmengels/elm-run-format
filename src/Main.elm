module Main exposing (Model, Msg, main)

import Array exposing (Array)
import Capabilities exposing (Stdin)
import Cli exposing (Env)
import Cli.Option as Option
import Cli.OptionsParser as OptionsParser exposing (with)
import Cli.OptionsParser.BuilderState as BuilderState
import Cli.Program as Program
import Dict exposing (Dict)
import ElmSyntaxParserLenient
import ElmSyntaxPrint
import Fs exposing (FileSystem, FsError(..))
import Json.Decode as Decode exposing (Decoder)
import Set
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


init : Env -> Cmd Msg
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
                            reformatInputs fs env.env inputsAndOutput
                                |> Task.perform (\successes -> Done (List.all identity successes))


reformatInputs : FileSystem -> Dict String String -> InputsAndOutput -> Task x (List Bool)
reformatInputs fs env inputsAndOutput =
    case inputsAndOutput of
        MultipleInputs options ->
            reformatMultipleInputs fs options

        SingleInput { input, output } ->
            case input of
                FromPath filePath ->
                    Fs.readTextFile fs filePath
                        |> Task.andThen
                            (\source ->
                                case output of
                                    Just outputPath ->
                                        Fs.createDirectory fs (pathDirname outputPath)
                                            |> Task.andThen (\() -> parseAndWrite fs outputPath source)

                                    Nothing ->
                                        parseAndWrite fs filePath source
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
                                                let
                                                    _ =
                                                        Debug.log "TO STDOUT" output
                                                in
                                                Debug.todo "Print newSource to stdout"

                                            Just outputFile ->
                                                writeFile fs outputFile source
                            )
                        |> Task.onError (\_ -> Task.succeed False)
                        |> Task.map List.singleton

        FindElmJson validate ->
            findElmJson fs env
                |> Task.andThen
                    (\elmJsonPath ->
                        Fs.readTextFile fs elmJsonPath
                            |> Task.andThen
                                (\elmJson ->
                                    case Decode.decodeString (jsonDecoder elmJsonPath) elmJson of
                                        Ok sourceDirectories ->
                                            let
                                                projectRootPath : Path
                                                projectRootPath =
                                                    pathDirname elmJsonPath
                                            in
                                            reformatMultipleInputs fs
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
            Task.fail (Fs.NotFound ".")


findNearestElmJson : FileSystem -> Array String -> Task FsError Path
findNearestElmJson fs pathSegments =
    if Array.isEmpty pathSegments then
        Task.fail (Fs.NotFound "")

    else
        let
            path : String
            path =
                Array.push "elm.json" pathSegments |> Array.toList |> String.join "/"
        in
        Fs.stat fs path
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


reformatMultipleInputs : FileSystem -> { validate : Bool, paths : List Path } -> Task x (List Bool)
reformatMultipleInputs fs { validate, paths } =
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
                    |> List.map (\file -> reformatFile fs validate file)
                    |> Task.sequence
            )


findAllElmFiles : FileSystem -> String -> Task x (List String)
findAllElmFiles fs dir =
    Fs.walkTree fs dir (Just "*.elm") Fs.Any
        -- TODO Remove String.dropLeft when Fs.walkTree changes
        |> Task.map (\( paths, _ ) -> List.map (\p -> pathJoin dir (String.dropLeft 2 p)) paths)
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


reformatFile : FileSystem -> Bool -> Path -> Task x Bool
reformatFile fs validate filePath =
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
                            parseAndWrite fs filePath source

                    Nothing ->
                        -- TODO Print error
                        -- Cli.println ("Could not parse " ++ filePath)
                        Task.succeed False
            )
        |> Task.onError (\_ -> Task.succeed False)


parseAndWrite : FileSystem -> Path -> String -> Task x Bool
parseAndWrite fs filePath source =
    case parseAndFormat source of
        Just newSource ->
            writeFile fs filePath newSource

        Nothing ->
            -- TODO Print error
            -- Cli.println ("Could not parse " ++ filePath)
            Task.succeed False


writeFile : FileSystem -> String -> String -> Task x Bool
writeFile fs filePath source =
    Fs.writeTextFile fs filePath source
        -- TODO Print success after write
        |> Task.map
            (\_ ->
                let
                    _ =
                        Debug.log "Reformatted" filePath
                in
                True
            )
        |> Task.onError (\_ -> Task.succeed False)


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


type alias Model =
    ()


main : Cli.Program Model Msg
main =
    Cli.program
        { init = \env -> ( (), init env )
        , update = \msg () -> ( (), update msg )
        , subscriptions = \() -> Sub.none
        }
