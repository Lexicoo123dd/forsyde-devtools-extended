# C Code Generation Using Actor Templates

This document describes how to generate C code using actor templates and the supporting libraries. It covers two execution models: single-core and multicore execution.

Both implementations use the same actor templates, buffer abstractions, and actor function definitions. The main differences concern input handling, buffer initialization, scheduling, and synchronization.

<!-- The implementation is loosely based on `/examples/implementation/platform_independent/main_platform_independent.c`. -->

# 1. Common Components

This section describes the components shared by both execution models. These include the buffer and actor templates, target platform configuration, and actor function definitions.

## 1.1 File Structure

A generated C program consists of the following main parts:

1. Header imports and macro definitions.
2. ActorSDFXY function implementations.
3. The `main()` function, which initializes the environment, buffers, and executes the schedule.

The single-core and multicore implementations share this general structure, although their imports, buffer declarations, and execution logic differ.

## 1.2 Types and Buffers

A token refers to data transferred between actors. A token can have any supported C data type, and a system can use multiple types.

Buffer implementations are generated using macros. Each data type used by the system requires a corresponding buffer definition.

For example, a system using `int` and `float` requires the following definitions:

```c
DEFINE_BUFFER(floatbuf, float)
DEFINE_BUFFER(intbuf, int)
```

The buffer name is constructed using the data type and the `buf` suffix. The resulting buffer type is, for example, `intbuf_buffer`.

For types that do not have a direct translation from Haskell to C, an appropriate C representation must be used. For example, a Boolean value can be represented as an `int` in C.

The buffer macro definitions are located in:

`templates/include/buffer_template`

## 1.3 ActorSDF Templates

Actor functions are also generated using macros. The macro defines the function signature based on the number and types of the actor's inputs and outputs.

The naming convention consists of:

- A name formed from the first letter of each input and output type. This follows a form of Hungarian notation and helps ensure unique function names.
- `X`, representing the number of input ports.
- `Y`, representing the number of output ports.

For example:

```c
DEFINE_ACTOR_12(i_ii, int, int, int)
DEFINE_ACTOR_22(fi_ii, float, int, int, int)
```

The first example defines an actor with one input and two outputs. The second defines an actor with two inputs and two outputs.

The macro definitions are located in:

`templates/include/actor_templates.h`

## 1.4 Target Platform

The target platform is specified using the `PLATFORM` preprocessor variable.

```c
#define PLATFORM PC
```

This allows platform-specific functionality to be handled through the common library. The `include/common.h` header uses this definition to include the appropriate platform abstractions and actor templates.

The supported platforms include PC and PICO2. Additional platform-specific requirements are described in the multicore implementation section.

## 1.5 Actor Functions

Actor functions contain the actual computations performed by the actors. When using the actor templates, all actor functions should have the signature `static void`.

The functions operate exclusively on input and output token pointers. They do not handle buffer operations or scheduling themselves; these responsibilities are handled by the actor templates.

For example:

```c
// D = actor22SDF (2,1) (1,2) f_d where
// f_d [x,y] [z] = ([x + y + z], [x + y, x + y + z])

static void f_d(int *in1, int *in2, int *out1, int *out2) {
    out1[0] = in1[0] + in1[1] + in2[0];
    out2[0] = in1[0] + in1[1];
    out2[1] = in1[0] + in1[1] + in2[0];
}
```

The argument order follows the port order of the actor. Tokens with the lowest index must be consumed and produced first.

The actor functions are identical regardless of whether the program executes on a single core or multiple cores.

## 1.6 Inputs
If the `--input-type` flag is used for the compiler, and this variable is set to `predefined`,
instead of relying on `scanf` to feed input tokens, the code should use a file called
`input.h` defining the following variables:

```C
#define NUM_ITERATIONS x
#define RATE_signalName y
```

where `x` is how many hyperperiods the provided input signal contains. Furthermore, the inputs need to be defined following the naming conventions of the `input_` variables, example file

```C
static const type input_s_in_x[NUM_ITERATIONS*RATE_signalName] = {1,2,3,4};
static const type input_s_in_y[NUM_ITERATIONS*RATE_signalName] = {1,2,3,4};
```

This file needs to be imported in this mode in the C code with
```c
#include "input.h"
```
# 2. Single-Core Implementation

The single-core implementation executes the entire actor schedule sequentially in the `main()` function.

Input is received through standard input using `scanf()`, and non-blocking buffers are used to transfer tokens between actors.

## 2.1 Header Imports and Definitions

The beginning of a single-core program contains the platform definition, standard library imports, and buffer and actor macro definitions.

For example:

```c
#define PLATFORM PC
#include <stdio.h>
#include "include/common.h"

DEFINE_BUFFER(intbuf, int)
DEFINE_BUFFER(floatbuf, float)

DEFINE_ACTOR_22(ii_ii, int, int, int, int)
DEFINE_ACTOR_11(i_f, int, float)
DEFINE_ACTOR_11(f_b, float, int)
```

Each buffer and actor definition corresponds to a type or actor used in the SDF graph.

## 2.2 Main Function and Initialization

The `main()` function starts by initializing the environment.

```c
int main() {
    init();
```

The `init()` function is provided through `common.h` and performs the initialization required by the target platform. This means that the compiler implementation does not need to handle platform initialization directly.

## 2.3 Input and Output Variables

When using standard input, temporary variables are required for reading input tokens.

A return variable is also declared to check whether `scanf()` successfully reads the input.

```c
int status;
int input_a[2];
float input_b[1];
float output;
```

Each input signal requires its own temporary array. The array size corresponds to the number of tokens consumed from that input during a firing.

Output variables are scalar variables used to temporarily store tokens read from output buffers before printing them.

## 2.4 Buffer Initialization

Buffers are initialized locally inside the `main()` function.

For single-core execution, non-blocking buffers are used:

```c
intbuf_buffer *s_in = intbuf_nonblocking_new(3);
intbuf_buffer *s_out = intbuf_nonblocking_new(1);
```

The argument specifies the buffer capacity.

The buffer type must correspond to the data type of the tokens transferred through it.

## 2.5 Initial Tokens

Before the schedule starts executing, any initial tokens in the SDF graph must be inserted into their corresponding buffers.

This is done using the appropriate buffer write function.

For example:

```c
// Initial int token on buffer s_4
intbuf_write(s_4, 0);

// Initial float token on buffer s_3
floatbuf_write(s_3, 3.2f);
```

Initial tokens must be inserted before the main execution loop.

## 2.6 Schedule Execution

The actor schedule is executed inside a `while` loop.

```c
while (1) {
    // Input processing
    // Actor schedule
    // Output processing
}
```

The loop continues until input is exhausted or another termination condition is reached.

### 2.6.1 Input Processing

At the beginning of each iteration, input tokens are read from standard input using `scanf()`.

Each input signal has a corresponding input-processing block consisting of three steps:

1. Read the required tokens using `scanf()`.
2. Check whether the read operation was successful.
3. Write the tokens into the corresponding input buffer.

For example, if an actor consumes two integer tokens:

```c
for (int i = 0; i < 2; i++) {
    status = scanf("%d", &input_a[i]);
}

if (status < 1) {
    break;
}

for (int i = 0; i < 2; i++) {
    intbuf_write(s_in_a, input_a[i]);
}
```

The format specifier must match the input data type. For example, `%d` is used for integers.

The upper bound of the reading loop corresponds to the number of tokens required by the input during that firing.

The return value from the final `scanf()` call is checked. If it is less than one, the main loop terminates.

All `for` and `if` scopes must be enclosed in curly braces.

### 2.6.2 Actor Scheduling

After all input tokens have been read and written to their respective buffers, the actor schedule is executed.

Actors are called using the generated `actorXYSDF()` functions.

For example:

```c
// type(a_1)=int, type(a_4)=float, type(a_3)=float
if_f_actor21SDF(2, 1, 1, a_1, a_4, a_3, f_c);
```

The arguments specify the consumption rates, production rates, input buffers, output buffers, and actor function.

For an `actorXYSDF` function, the arguments are organized as follows:

- First X arguments: token consumption rates for the input ports.
- Next Y arguments: token production rates for the output ports.
- Next X arguments: input buffer pointers.
- Next Y arguments: output buffer pointers.
- Last argument: function pointer to the actor computation.

The actor template handles token consumption, execution of the actor function, and production of output tokens.

### 2.6.3 Output Processing

After the schedule has executed, output tokens are read from the output buffers and printed.

For example:

```c
for (int i = 0; i < 2; i++) {
    intbuf_read(s_out, &output);
    printf("%d ", output);
}

printf("\n");
```

The output buffer is read using the appropriate buffer read function. The token is stored in a temporary variable and printed using a format specifier matching its data type.

A newline is printed after all output tokens for the current schedule iteration have been processed.

## 2.7 Cleanup

After the execution loop terminates, all allocated buffers must be freed.

For example:

```c
intbuf_free(s_in_a);
intbuf_free(s_out);
```

The appropriate free function must be called for every buffer that was initialized.

Finally, the program returns:

```c
return 0;
```

# 3. Multicore Implementation

The multicore implementation distributes the actor schedule across multiple cores. Instead of executing the entire schedule sequentially in `main()`, each core executes its assigned actors in a separate function.

The cores communicate through shared buffers. Blocking buffers are used to synchronize token production and consumption between the cores.

Unlike the single-core implementation, multicore execution currently only supports predefined input. Reading input through standard input using `scanf()` is not supported.

## 3.1 Header Imports and Definitions

The multicore implementation requires additional imports for parallel execution and predefined input.

For PC, the imports are:

```c
#define PLATFORM PC
#include <pthread.h>
#include "include/common.h"
#include <stdio.h>
#include "input.h"
```

For PICO2, the imports are:

```c
#define PLATFORM PICO2
#include "pico/multicore.h"
#include "include/common.h"
#include <stdio.h>
#include "input.h"
```

The `pthread.h` header is used for thread management on PC, while PICO2 uses its multicore library.

The `input.h` header provides the predefined input data.

The buffer and actor macro definitions are the same as in the single-core implementation.

## 3.2 Global Buffer Declarations

In the multicore implementation, buffers are declared as global variables rather than locally inside `main()`.

This allows all core functions to access the same buffers without passing them as function arguments.

For example:

```c
intbuf_buffer *s_in;
intbuf_buffer *s_out;
intbuf_buffer *s_3;

floatbuf_buffer *s_4;
```

The buffers are initialized later in `main()`.

Global buffer declarations simplify communication between core functions because each core can directly access the buffers it requires.

## 3.3 Predefined Input
Multicore execution only uses predefined input from `input.h`.

The input values must be provided in static arrays. Input through standard input using `scanf()` is currently not supported.

The input data is accessed directly by the core responsible for handling that input.

## 3.4 Buffer Initialization

All buffers are initialized in `main()`, but their declarations remain at the global scope.

Multicore execution requires blocking buffers.

For example:

```c
int main() {
    init();

    s_in = intbuf_blocking_new(3);
    s_out = intbuf_blocking_new(1);
}
```

Blocking buffers are necessary because actors may execute concurrently on different cores.

If an actor attempts to read from an empty buffer, it waits until the required tokens have been produced. Similarly, writing to a full buffer waits until space becomes available. The blocking mechanism is called `spsc queue` (single producer single consumer)

This provides synchronization between the cores through their shared buffers.

## 3.5 Initial Tokens

Initial tokens are inserted into buffers before the core functions start executing.

The procedure is the same as in the single-core implementation, using the corresponding buffer write functions.

For example:

```c
intbuf_write(s_1, 0);
```

The initial tokens must be available before the threads or cores begin executing their assigned schedules.

## 3.6 Core Functions

The actor schedule is divided between core functions.

Each core function executes the actors assigned to that core. The functions run concurrently, and communication between them takes place through the shared buffers.

For example, a program using two cores may define:

```c
void *run_core_0(void *arg) {
    // Actors assigned to core 0
    return NULL;
}

void *run_core_1(void *arg) {
    // Actors assigned to core 1
    return NULL;
}
```

The core functions contain the actor calls belonging to their respective schedules.

### 3.6.1 Input Handling

The core responsible for reading input accesses the predefined arrays from `input.h`.

Input arrays may contain multiple tokens for each hyperperiod. To access the correct token, the current iteration and the token position within that iteration are used.

For example:

```c
int i_s_in_a = 0;

for (int i = 0; i < intbuf_contained(s_in); i++) {
    intbuf_write(
        s_in_a,
        input_s_in_a[iteration_current * RATE_s_in_a + i_s_in_a]
    );

    i_s_in_a = i_s_in_a + 1;
}
```

Here:

- `iteration_current` identifies the current hyperperiod.
- `RATE_s_in_a` represents the number of tokens associated with the input signal in one hyperperiod.
- `i_s_in_a` tracks the current position within that hyperperiod.

A separate cumulative index is maintained for each input signal. This is necessary because an input actor may consume tokens at multiple points during a hyperperiod.

The cumulative index is reset when moving to the next hyperperiod.

### 3.6.2 Actor Scheduling

Each core executes its assigned actors in the order specified by its local schedule.

Actor calls use the same `actorXYSDF()` functions as the single-core implementation.

For example:

```c
ii_ii_actor22SDF(1, 1, 1, 1, s_in, s_1, s_1, s_3, f_adder);
```

The actor templates handle the buffer operations, while the blocking buffers coordinate communication between cores.

The order of execution between cores is not necessarily fixed. Instead, the blocking buffers ensure that actors wait until their required input tokens are available.

### 3.6.3 Output Processing

The core responsible for producing the final output reads tokens from the output buffer and prints them.

For example:

```c
for (int i = 0; i < 1; i++) {
    intbuf_read(s_out, &output);
    printf("%d ", output);
}

printf("\n");
```

The output is processed in the same way as in the single-core implementation.

## 3.7 Thread Creation and Execution

On PC, the core functions are executed using POSIX threads.

The threads are created in `main()` using `pthread_create()`.

For example:

```c
pthread_t thread_1;

pthread_create(&thread_1, NULL, run_core_1, NULL);

run_core_0(NULL);

pthread_join(thread_1, NULL);
```

In this example, `run_core_1()` is started as a separate thread, while `run_core_0()` executes on the main thread.

The `pthread_join()` call waits for the created thread to finish before the program continues.

For PICO2, the corresponding multicore functionality is provided by the Pico multicore library.

## 3.8 Iteration Handling

The multicore implementation executes the predefined input over a specified number of iterations.

Each core function contains an iteration loop that controls how many times its assigned schedule is executed.

For example:

```c
for (int iteration_current = 0;
     iteration_current < NUM_ITERATIONS;
     iteration_current++) {

    // Execute the core's schedule
}
```

The input indices must be updated consistently with the current iteration so that the correct input tokens are accessed.

The number of iterations must be consistent across the core functions to ensure that the distributed schedules execute the intended number of times.

## 3.9 Cleanup

After all core functions have finished executing, the threads must be joined before the shared buffers are freed.

Once execution has completed, all allocated buffers are released using their corresponding free functions.

For example:

```c
pthread_join(thread_1, NULL);

intbuf_free(s_in);
intbuf_free(s_out);
```

This ensures that buffers are not freed while another core is still accessing them.

# 4. File Generation Overview

The generated C code follows the same underlying SDF graph and actor definitions regardless of the execution model.

The single-core implementation executes the complete schedule sequentially and obtains input through standard input. The multicore implementation distributes the schedule across multiple cores and uses blocking buffers to synchronize communication between them.

The actor functions and actor templates remain unchanged between the two implementations. The code generation process instead determines how buffers, inputs, and actor schedules are organized according to the selected execution model.