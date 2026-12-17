# User Guide
This user guide provides usage information for the ForSyDe DevTools compiler, language server, and VSCode visualiser extension. Additionally, the guide outlines the programming restrictions which need to be followed when developing ForSyDe Shallow models for these development tools.

## Using the compiler
The output of the usage and help prompts for the ForSyDe DevTools compiler is shown below for reference:
```sh
$ stack exec forsyde-compiler-exe -- --help
ForSyDe DevTools

Usage: forsyde-compiler-exe INPUT [(-o|--output OUTPUT) | --stdout]
                            [--output-c | --output-core | --output-forsyde-ir |
                              --output-forsyde-ir-json |
                              --output-procedural-ir | --output-schedule]
                            [-t|--target TARGET] [--input-type INPUTTYPE]
                            [--runs RUNS] [--forsyde-pkgpath ARG]
                            [--schedule-strategy|--strategy STRATEGY]
                            [-c|--cores NUM_CORES] [--benchmark]

  Compile a ForSyDe model

Available options:
  INPUT                    Input filename
  -o,--output OUTPUT       Output filename
  --stdout                 Print output to stdout
  --output-c               Output file in C (default)
  --output-core            Output file in Core
  --output-forsyde-ir      Output file in ForSyDe-IR
  --output-forsyde-ir-json Output file in ForSyDe-IR-JSON
  --output-procedural-ir   Output file in Procedural-IR
  --output-schedule        Output the SDF schedule to file instead of code
  --output-forsyde-io      Output file in ForSyDeIO .fiodl format
  -t,--target TARGET       Target platform for C code. (PC default, PC and PICO2
                           supported)
  --input-type INPUTTYPE   Source of input tokens for the SDF models in the C
                           code. (stdin default, stdin and predefined supported)
  --runs RUNS              How many times to loop input data, when input mode is
                           set to 'predefined'. 1 By default, pass an integer
                           for a limited number or 'inf' to run the program
                           perpetually
  --forsyde-pkgpath ARG    The path to the ForSyDe Shallow package (unspecified
                           by default)
  --schedule-strategy,--strategy STRATEGY
                           Scheduling strategy to use: greedy (default),
                           hu-level
  -c,--cores NUM_CORES     Number of cores to use for multi-core scheduling
                           (default: 2)
  --benchmark              Include BENCH_START() and BENCH_END() timing hooks in
                           generated C code (disabled by default)
  -h,--help                Show this help text
```

By default return all the generated files in the folder `output`, except `--stdout` that dumps the result to stdout. C outputs are handled differently from the other output formats. 
### Other formats
All other formats follows this pattern (if no name is specified), `output/output-format/file_name.output-format`. So the `.fir` of example `SDF_example_001.hs` is placed in `output/forsyde-ir/SDF_example_001.fir`. If a name is given (`-o`) then only the `file_name` is changed.

### C
C output is handled differently because it requires includes, so a *project* is created. This includes everything that is needed to compile the C code, including a makefile. The *project* folder is defined as `output/project_name`, and by default it is the compiled file name (e.g `output/SDF_example_001/`). The output flag outputs the C-file according to:
- `-o test_1` -> `output/test_1/main.c`
- `-o test_1.c` -> `output/test_1/test_1.c`
- `-o test_1/test_2.c` -> `output/test_1/test_2.c` (this way multiple C-files can be generated in the same project)

A makefile is also generated in the project with the appropriate flags. `make` will compile all C-files, or a specific file can be compiled with `make <filename>`.

### PICO 
<span style="color: red; font-size: 24px;">**NEEDS TO BE CHECKED (Noah)!**<br></span>
To build the version for the ES-LabKit you need an existing project of the [ES-Lab-Kit](https://gits-15.sys.kth.se/mabecker/ES-Lab-Kit.git) repository created with `newembproj -noRTOS <name>`.
Specify `--target=PICO2` to `forsyde-compiler-exe` so the right headers are included.
Link the include directory as above and build according to the instructions.
There is some additional [documentation for it](es-labkit-board.md) which can be useful if you are working with the board.

## Using the VSCode extension

Once the extension is installed, it can be used on supported models. To try it
out, select one from the `examples/model` directory, e.g. `SDF_example_002.hs`.
Select "Open in Diagram" from the right-click menu inside the source file
editor if it does not open automatically.

If you see no image the first time that is expected. This is due the client
layout being disabled by default in the KLighD extension. In the cog-wheel of
the diagram window, first check "Debug Options" and then check "Client
Layout" at the bottom of the settings list which should make the diagram
visible. The setting should persist, but if you get no diagram it is a good
thing to check.

![location of the debug option](../Resources/Pictures/klighd-debug.png)
![location of the client layout option](../Resources/Pictures/klighd-client-layout.png)

Once you have a diagram, you can get to the source code related to the visual
element being rendered by clicking on it, which will select it in the window
with the source code editor. The language server currently does not support the
reverse, i.e. selecting the diagram element when clicking in the source code.

If at any point while using the Visualiser VSCode extension, the ForSyDe DevTools language server crashes, you can restart the extension using the `ctrl+shift+p` command and selecting "Developer: Reload Window" (start typing "reload window" in the text field if it does not appear). This might happen because certain edge cases are not caught when attempting to visualise an invalid model or incomplete Haskell code.

If you have no diagram (or an outdated one) or the "Current synthesis:"
drop-down is empty, try the above step. For further debugging you can select
"ForSyDe DevTools LSP" in the Output window. E.g. in the case when the language
server complains about not finding ForSyDe Shallow when importing it, recheck
the build instructions (likely for stack).

## Using the language server separately
The output of the usage and help prompts for the ForSyDe DevTools language
server is shown below for reference:
```sh
$ stack exec forsyde-lsp-exe -- --help
ForSyDe DevTools

Usage: forsyde-lsp-exe [--tcp | --stdio] [-a|--address IP] [-p|--port PORT] 
                       [INPUT | --input-client] [--forsyde-pkgpath ARG]

  Run a ForSyDe LSP

Available options:
  --tcp                    Protocol communication over TCP (default)
  --stdio                  Protocol communication over standard input/output
  -a,--address IP          Host IP
  -p,--port PORT           Host TCP Port
  INPUT                    Input filename (debug option), if unset get file from
                           client
  --input-client           Input from client (default)
  --forsyde-pkgpath ARG    The path to the ForSyDe Shallow package (unspecified
                           by default)
  -h,--help                Show this help text
```

The language server can be run separately which is primarily useful during
development or when using KLighD CLI. To run the VSCode extension using the
language server separately, launch VSCode with `dev=1 code`.

This can also be combined with running the VSCode extension without installing
it:
```sh
code --extensionDevelopmentPath=$PWD/vscode-ext
```

When the language server is run on an input file directly it outputs the JSON
message which would be sent to the language client when the model is
visualised (with some small differences).

To run with KLighD CLI:
```sh
cabal run forsyde-lsp-exe
# In a separate shell
./klighd-linux --ls_port 5007 <path/to/model.hs>
```

This will open up a new tab in the browser with the visualiser.

## Programming guidelines and restrictions

Examples of supported ForSyDe Shallow models can be found in the [examples/model](../../examples/model) directory. It is highly recommended to read through them and follow their style when using the ForSyDe DevTools.

### Restrictions/Limitations
The following is a set of programmer restrictions which limit what the compiler accepts as input Haskell and ForSyDe code.

- The input program should be a correct Haskell/ForSyDe program. ForSyDe DevTools currently does not have any input validity checking mechanisms.
- Netlists can only be defined using the identifier `system`.
- `where` scopes are not allowed to be nested except for the initial module scope.
    Example of unallowed pattern:
    ```Haskell
    system :: Signal Int -> Signal Int
    system s_in = s_out where
      s_out = p_1 s_in
        where
          p_1 = actor11SDF 1 1 f
          f [x] = [x]
    ```
    Define a separate function instead:
    ```Haskell
    system :: Signal Int -> Signal Int
    system s_in = s_out where
      s_out = p_1 s_in
    p_1 = actor11SDF 1 1 f
    f [x] = [x]
    ```
- Inline process constructor applications in the system are not supported.
    Example of unallowed pattern:
    ```Haskell
    system :: Signal Int -> Signal Int
    system s_in = s_out where
      s_out = delaySDF [0] s_in
    ```
    Define a separate function instead:
    ```Haskell
    system :: Signal Int -> Signal Int
    system s_in = s_out where
      s_out = d_1 s_in
    d_1 = delaySDF [0]
    ```
- The keyword `undefined` is not supported for inline cases, such as: 
  Or
  ``` Haskell
    a_a :: Signal Int -> Signal Int -> Signal Int
    a_a s_1 s_2 = actor21SDF (1, 1) 1 undefined s_1 s_2
  ```
  Or
  ``` Haskell
    a_a = actor21SDF (1, 1) 1 undefined
  ```
  But works for cases like this, here the function is still defined but the content is undefined (this generates C code but that code does not compile):
  ``` Haskell
    add :: [Int] -> [Int] -> [Int]
    add x y = undefined
  ```
- Only signals are allowed inside the system.
    Example of unallowed pattern:
    ```Haskell
    system :: Signal Int -> Signal Int
    system s_in = s_out where
      s_out = d_1 s_in
      d_1 = delaySDF [0]
    ```
    Define a separate function instead:
    ```Haskell
    system :: Signal Int -> Signal Int
    system s_in = s_out where
      s_out = d_1 s_in
    d_1 = delaySDF [0]
    ```
- Signals cannot be implicitly split.
    Example of unallowed pattern:
    ```Haskell
    system :: Signal Int -> (Signal Int, Signal Int)
    system s_in = (s_out, s_1) where
      s_1 = p_1 s_in
      s_out = p_2 s_1
    -- ...
    ```
    Split the signal explicitly instead:
    ```Haskell
    system :: Signal Int -> (Signal Int, Signal Int)
    system s_in = (s_out, s_1b) where
      s_1 = p_1 s_in
      (s_1a, s_1b) = p_split s_1
      s_out = p_2 s_1a
    p_split = actor12SDF 1 (1, 1) split
    split [x] = ([x], [x])
    -- ...
    ```

# What is supported

- *Generic types system*. All types are not immediately supported, and needs to be added. Currently only **Int, Float and Bool** are supported right now. (Adding more should not be too hard though, see [types](../Compiler/types.md) for more details)
- **If** statements are supported, that includes **Case** (see [examples](../../examples/model/SDF_if_examples/)). 
- Supported operators are **Relational (<, <=, >, >= , ==, !=(/=))** (see [examples](../../examples/model/SDF_relational_examples/)) and **Logical (&&, ||, not)** (see [examples](../../examples/model/SDF_logical_examples/)), basic **Arithmetic (+, \*, div(integer div), /(float div), -, )**
- Haskell code into **GHCore**, **ForSyDeIR**,**ProceduralIR**,**ForSyDeIO**,**ForSyDeIRJSON**,**Schedule**
- Can generate multicore code, [README](../../README.md) in root gives an example of this. The flags have been detailed above (**MAYBE A MORE DETAILED EXAMPLE OF ALL THE FLAGS FOR THIS?**) and more technical details can be [here](../Compiler/scheduler.md) 
- Generation `.fiodl` files can be done with the `--output-forsyde-io` flag, these files should be used as input for programs such as `IdeSyDe`. 
- Visualizer things ...
- 
