# Quick Start

## Dependencies
`Stack`
`GHC 9.10.3`

Easiest way to install these is to install [`GHCup`](https://www.haskell.org/ghcup/install/), run `ghcup tui` in a terminal, and install `GHC 9.10.3` and the recommended `Stack` version.

## Compilation
Clone the repository and run `stack install` in it:
```
git clone git@github.com:sthaeron/forsyde-devtools.git 
cd forsyde-devtools
stack install
```

First time compiling will take longer as it has to compile large dependencies.

To test that the compiler and lsp work, run from the repository root:
```
stack exec forsyde-compiler-exe -- --help
stack exec forsyde-lsp-exe -- --help
```

## Generating & running C output
### Singlecore
A simple example to test after installing the project. Run the following command: 
<br>`stack exec forsyde-compiler-exe -- examples/model/SDF_full_example.hs --output-c`<br>
This builds a C project at path `output/SDF_full_example/`, where these files are found:<br>
* main.c
* Makfile
* include/

Then to compile just run `make` and binary called `main` is created. This example is a accumulator actor, a average actor (takes 3 inputs) and a checker actor. 3 inital inputs being `1 2 3` results in `0`, then the next 3 being `2 3 4` results in `1` and now anything results in `1` beacuse of the accumulator.
### Multicore example
To compile a multocre code, run this command: 
<br>`stack exec forsyde-compiler-exe -- examples/model/SDF_example_008.hs --output-c --strategy hu-level -c 2`<br>
Builds a project at path `output/SDF_example_008/`, whith these files:<br>
* main.c
* Makefile
* input.h
* include/

Before compiling the project, the input.h needs to be modified (if already compiled remove the old binary). Initally the `input.h` file is empyt (0), so the input list it defines need to be filled out. To modify, add the desired input content in the list and if the content is more than `RATE_...*NUM_ITERATION`, increase `NUM_ITERATION` and not the `RATE_...` defintion. Then for `example008` could have the input x could be `1 2 3` and input y `4 2 5` (and `NUM_ITERATION` is changed to 3). See the example down below, copy this to ensure a correct example.
``` C
#ifndef INPUT_H
#define INPUT_H

#define NUM_ITERATIONS 3
#define iteration_max NUM_ITERATIONS

/* Input consumption rates per schedule period and placeholder input arrays */
#define RATE_s_in_x 1
static const int input_s_in_x[NUM_ITERATIONS * RATE_s_in_x] = {1, 2, 3};

#define RATE_s_in_y 1
static const int input_s_in_y[NUM_ITERATIONS * RATE_s_in_y] = {4, 2, 5};

#endif // INPUT_H

```
Now compile and run the binary, the resulting ouput would then be `5 9 17`
## Final words
More flags for controlling the output can be seen with `stack run -- --help`.

For more details on using the tool, see the more detailed instructions in the [user guide](user-guide.md).
