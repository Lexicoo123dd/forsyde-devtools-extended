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
Run the following from the repository root:
```
stack exec forsyde-compiler-exe -- examples/model/SDF_example_001.hs
```
Alternatively as a shortcut:
```
stack run -- examples/model/SDF_example_001.hs
```

To run the generated output:
```
cd output/SDF_example_001/
make
./main
```

## Final words
More flags for controlling the output can be seen with `stack run -- --help`.

For more details on using the tool, see the more detailed instructions in the [user guide](user-guide.md).
