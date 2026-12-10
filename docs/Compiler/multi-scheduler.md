# SDF Scheduling

This document describes the scheduling implementation in
`Compiler.Scheduler`, based on the current Haskell modules:

-   `Compiler.Scheduler.Common`
-   `Compiler.Scheduler.Greedy`
-   `Compiler.Scheduler.HuLevel`
-   `Compiler.SchedulerMain`

The scheduler accepts a ForSyDe intermediate-representation (`IRSystem`)
and produces a schedule together with buffer-size information and
delay-buffer mappings. Two scheduling strategies are currently exposed:
a single-core greedy scheduler and a multi-core Hu-level list scheduler.

## 1. Overview

Scheduling is performed in three broad stages:

1.  **SDF analysis and preprocessing** converts the `IRSystem` into
    actors and FIFO edges, derives the topology matrix and repetition
    vector, and calculates I/O buffer requirements.
2.  **Strategy-specific scheduling** generates an execution order using
    either the greedy token-driven algorithm or the Hu-level multi-core
    algorithm.
3.  **Buffer analysis and schedule reporting** calculates internal
    buffer requirements and stores the result in the common `Schedule`
    representation.

The public entry points are:

``` haskell
generateSchedule :: SchedulingStrategy -> IRSystem -> Either String Schedule

prettySchedule :: IRSystem -> Schedule -> String
```

## 2. Module Architecture

  |Module |Responsibility|
  |---|---|
  |`Compiler.Scheduler.Common`         | Shared types, IR conversion, graph operations, topology-matrix and repetition-vector analysis, and buffer calculations.|
  |`Compiler.Scheduler.Greedy`         | Single-core greedy PASS schedule generation and pretty-printing.|
  |`Compiler.Scheduler.HuLevel`        | APG construction, Hu-level calculation, multi-core list scheduling, metrics, and pretty-printing. |
  |`Compiler.SchedulerMain`            |Unified public interface that dispatches to the selected strategy.|


Both scheduling algorithms use the common SDF analysis and share the
same schedule representation. Strategy-specific logic is kept in the
corresponding module. Therfore it is easy to add another scheduling solution on this architecture,
just add a new stratgey and make implement it. 

## 3. Common SDF Infrastructure

### 3.1 Actors and edges

The common representation models an SDF graph using actors and directed
FIFO edges:

``` haskell
data Actor = Actor
  { name    :: IRId
  , isInput :: Bool
  }

data Edge = Edge
  { edgeName   :: IRId
  , src        :: Actor
  , dst        :: Actor
  , prod       :: Int
  , cons       :: Int
  , isDelay    :: Bool
  , initTokens :: Int
  , buffers    :: Maybe [(IRId, IRId)]
  }
```

An edge represents a channel from `src` to `dst`. A firing of the source
produces `prod` tokens, and a firing of the destination consumes `cons`
tokens. `initTokens` stores the initial token count for a delay edge.
`buffers` optionally records the signal-to-delay-buffer mappings
associated with an edge.

An actor is marked as an input actor when it receives a signal from a
global input, or when its name is itself a global input name. The
scheduling algorithms use this flag when deciding whether an actor with
no internal incoming edges is allowed to fire.

### 3.2 Actor instances

An individual firing is represented by an actor identifier and a
one-based instance number:

``` haskell
type ActorInstance = (IRId, Int)
```

For example, `("actorA", 2)` represents the second firing of `actorA` in
the schedule period.

`tagInstances` assigns these instance numbers to an ordered sequence of
actor identifiers. The numbering is maintained independently for each
actor.

### 3.3 Schedule representation

Both algorithms produce the common `Schedule` type:

``` haskell
data SchedulingStrategy
  = Greedy
  | HuLevel Int

data Schedule = Schedule
  { schedStrategy     :: SchedulingStrategy
  , schedPerCore      :: [[ActorInstance]]
  , schedBufferSizes  :: [(IRId, Int)]
  , schedDelayBuffers :: [(IRId, IRId)]
  , schedMetrics      :: Maybe ScheduleMetrics
  }
```

`schedPerCore` is a list of firing sequences, one sequence per core:

-   A greedy schedule contains one row.
-   A Hu-level schedule contains one row for each configured core.

The remaining fields contain buffer sizes, delay-buffer mappings, and
optional performance metrics. The metrics type is:

``` haskell
data ScheduleMetrics = ScheduleMetrics
  { totalWork         :: Int
  , criticalPath      :: Int
  , makespan          :: Int
  , actualSpeedup     :: Double
  , theoreticalSpeedup :: Double
  }
```

Greedy schedules currently do not populate `schedMetrics`. Hu-level
schedules populate it for analyzed graphs; the empty-graph case has no
metrics.

### 3.4 Converting the ForSyDe IR

`convertIRSystem` converts an `IRSystem` into a list of `Actor`s and a
list of `Edge`s.
1. **Actor and Edge Construction**
    - Create actors for all `IRActor` nodes (excluding delays)
    - Mark actors as input if they receive signals from global inputs or are global inputs themselves
    - Create edges for signals that are not connected to delays, global inputs, or global outputs

2. **Delay Actor Folding**
    - Identify all `IRDelay` nodes in the constructors
    - Delay actors are folded into edges
    - For a delay between Actor A → Delay → Actor B, a single edge from A → B is created. Input signal id is used as the delay edge id.
    - Create a mapping of original signals and delay buffers.
    - Ignore delays connected to global I/O - if delay input comes from global input or output goes to global output, the delay edge is omitted.
    - Preserve initial token count from the delay constructor.

3. **Self-loop Validation**
    - Edges where the source and destination are the same actor (self-loops) are checked
    - If the production rate (`prod`) and consumption rate (`cons`) differ, the graph is considered invalid
    - Legal self-loops (prod == cons) are retained but do not contribute to the topology matrix

### 3.5 Topology Matrix and Repetition Vector Generation
- Generate the Topology Matrix from the input actors a nd edges
  - Self-loops are treated as zero rows in the matrix (do not affect the matrix)
- Calculate nullspace of the matrix and approximate to minimum integer
- Verify the approximated repetition vector

### 3.6 Empty graphs

If conversion produces no internal edges, `analyzeSDF` returns
`EmptyGraph`. In this case, each actor is assigned one firing for the
period. I/O buffer sizes and aliases are still calculated.

Both scheduling strategies handle this case separately rather than
running their normal internal-edge scheduling algorithm.

### 3.7 Token simulation

The common `fireOnce` operation simulates one actor firing:

1.  Consume `cons` tokens from every incoming edge.
2.  Produce `prod` tokens on every outgoing edge.

The greedy scheduler uses this operation to determine and update which
actors can fire. The buffer simulator uses the same production and
consumption rates to track token counts.

### 3.8 Buffer sizing

The final schedule includes internal and I/O buffer sizes.

#### Internal buffers

`simulateBufferUsage` receives an actor firing sequence and an initial
token count for every internal edge. It simulates the sequence and
records the maximum token count observed on each edge. That maximum is
returned as the required buffer size for that simulated sequence.

For a greedy schedule, the simulated sequence is the greedy firing
order.

For a Hu-level schedule, the implementation orders the scheduled firings
by start time, flattens them into an actor-index sequence, and passes
that sequence to the same buffer simulator. This is the buffer
calculation currently implemented for the multi-core strategy.

#### I/O buffers

`computeIOBufferSizes` calculates external input and output buffer
requirements separately:

-   **Input buffer:** destination actor consumption rate multiplied by
    that actor's repetition count.
-   **Output buffer:** source actor production rate multiplied by that
    actor's repetition count.

The I/O traversal follows delay connections to locate the first
non-delay process and records the signal aliases and delay-token
contribution encountered along the way.

The final `schedBufferSizes` combines the I/O buffer sizes with the
internal buffer sizes. `schedDelayBuffers` combines delay mappings and
aliases.

## 4. Greedy Scheduling

The greedy implementation is in `Compiler.Scheduler.Greedy`. It
generates a single-core Periodic Admissible Sequential Schedule (PASS)
by simulating token availability.

### 4.1 Algorithm

`greedySchedule` takes:

``` haskell
greedySchedule
  :: [Actor]
  -> [Edge]
  -> [Int]
  -> Either String [Int]
```

The arguments are the actor list, edge list, and repetition count for
each actor. The result is a sequence of actor indices.

The algorithm starts with each edge's initial token count and the full
repetition vector as the remaining firing counts. It then repeatedly:

1.  Examines actors in their list order.
2.  Checks whether each actor has enough tokens on all incoming edges.
3.  Allows an actor with no incoming edges to fire only if it is marked
    as an input actor.
4.  Selects the first fireable actor that still has remaining firings.
5.  Simulates that firing with `fireOnce`.
6.  Decrements the selected actor's remaining repetition count.
7.  Continues until all repetition counts reach zero.

The resulting order is therefore determined by actor-list order and the
current token state.

### 4.2 Deadlock and invalid graphs

The greedy scheduler returns an error if no actor can fire while
repetitions remain. It also reports an invalid graph if an actor has no
incoming edges but is not marked as an input actor.

### 4.3 Schedule generation

`generateGreedySchedule` first calls `analyzeSDF`.

For an analyzed graph, it:

1.  Runs `greedySchedule` using the repetition counts.
2.  Converts actor indices into actor identifiers.
3.  Tags the occurrences with `ActorInstance` indices.
4.  Simulates internal buffer usage using the resulting sequence.
5.  Combines internal and I/O buffer sizes and stores delay-buffer
    mappings.

The result has one core in `schedPerCore`, and `schedStrategy` is
`Greedy`.

For an `EmptyGraph`, all actors are tagged once and placed in the single
schedule row. The I/O buffer sizes and aliases are retained.

## 5. Hu-Level Multi-Core Scheduling

The multi-core implementation is in `Compiler.Scheduler.HuLevel`. It
first converts one SDF period into an Acyclic Precedence Graph (APG),
then schedules the APG's firing instances across a configured number of
cores.

### 5.1 APG representation

An APG vertex is an `ActorInstance`. A precedence edge is:

``` haskell
type PrecedenceEdge = (ActorInstance, ActorInstance)
```

A precedence edge `(u, v)` means that firing instance `u` must finish
before firing instance `v` can start.

The APG includes dependencies caused by both data availability and
successive firings of the same actor.

### 5.2 Constructing the APG

`createAcyclicPresedenceGraph` constructs the APG by simulating the SDF
graph for one period, using:

-   The actors and SDF edges.
-   The initial token count on each edge.
-   The repetition counts.
-   The topology matrix argument (which is present in the function
    interface but is not used by the current implementation).

The construction maintains a firing count for each actor and a token
count for each edge. It repeatedly visits actors in actor-list order and
fires an actor when:

-   It has not yet reached its repetition count; and
-   Every incoming edge has at least the required consumption tokens.

An input actor with no incoming edges can fire. A non-input actor with
no incoming edges is treated as an invalid graph.

For each new instance, the construction adds:

1.  **Self-precedence:** if this is not the actor's first firing, the
    previous firing of the same actor precedes the new firing.
2.  **Data precedence:** for each incoming edge, the required producer
    instances are added as predecessors.

The number of producer instances required for consumer firing (j) is
calculated by the `dFunction`:

\[ d(j) = `\left`{=tex}`\lceil`{=tex} `\frac{j \cdot c - t_0}{p}`{=tex}
`\right`{=tex}`\rceil`{=tex} \]

where:

-   \(j\) is the one-based consumer firing number;
-   \(c\) is the edge consumption rate;
-   (t_0) is the initial token count;
-   \(p\) is the edge production rate.

The implementation clamps this result to at least zero. The resulting
producer instances are connected to the consumer instance.

The simulation ends when no actor is runnable. The function then checks
that every actor has reached its repetition count. If not, APG
construction reports a deadlock.

### 5.3 Hu-level priorities

`computeHuLevels` assigns a level to every APG instance by processing
instances in reverse construction order.

For an instance (v), its level is:

\[ L(v) =
```{=tex}
\begin{cases}
w(v) & \text{if } v \text{ has no successors},\\
w(v) + \max\limits_{u \in succ(v)} L(u) & \text{otherwise.}
\end{cases}
```
\]

The level is the task's cost plus the largest level among its
successors: in other words, the weighted path length from the instance
to a sink, including the instance itself.

The scheduler passes a task-cost function to this calculation. The
current schedule generator supplies a cost of `1` for every actor, so
the computed levels are unweighted path lengths measured in firing
units.

### 5.4 Multi-core list scheduling

The list scheduler is exposed internally as:

``` haskell
listSchedulingHuLevel
  :: Int
  -> [ActorInstance]
  -> [PrecedenceEdge]
  -> (IRId -> Int)
  -> Either String [ScheduledFiring]
```

It rejects a non-positive core count. Each scheduled firing records its
core, actor instance, start time, and end time.

The scheduler maintains:

-   The current scheduling time.
-   Idle cores.
-   Active tasks and their finish times.
-   The number of unfinished predecessors for every instance.
-   A ready queue of instances whose predecessors have all completed.
-   The Hu-level of each instance.
-   An actor-to-core affinity map.

The scheduling loop works as follows:

1.  Complete all active tasks whose finish time is less than or equal to
    the current time.
2.  Mark their cores idle.
3.  Decrease the unfinished-predecessor count of their successors.
4.  Add successors whose predecessor count reaches zero to the ready
    queue.
5.  Sort ready instances by descending Hu-level. Ties are broken by the
    `ActorInstance` ordering.
6.  Consider idle cores in their current list order and choose the first
    ready task compatible with a core.
7.  Schedule the selected task on that core. Its duration is the value
    returned by the actor-cost function.
8.  Record the actor's core in the affinity map and continue.

An actor is assigned to the first core on which one of its instances is
scheduled. Later instances of that actor are restricted to that same
core. This affinity is by actor identifier, not by individual firing
instance.

If no task can be assigned while tasks are still running, the scheduler
advances time to the next active-task finish time. If no task is running
and not all instances have been scheduled, it reports a deadlock or
unreachable-task error.

### 5.5 Schedule generation and metrics

`generateHuLevelSchedule` validates that the core count is positive and
runs the common SDF analysis.

For an analyzed graph, it:

1.  Constructs the APG.
2.  Runs Hu-level list scheduling with unit task costs.
3.  Groups the scheduled instances by core and orders each core's
    sequence by start time.
4.  Simulates internal buffer usage using the firings ordered by start
    time.
5.  Calculates performance metrics.
6.  Combines internal and I/O buffer sizes and delay-buffer mappings.

The metrics are calculated as follows:
<br>**DO WE NEED MAT HERE**
-   **Total work (W):** the number of APG instances (firings).
-   **Critical path (L):** the maximum Hu-level in the APG. With the
    current unit task costs, this is the number of firings on the
    longest precedence path.
-   **Makespan:** the maximum scheduled finish time.
-   **Actual speedup:** (W / `makespan`), with a value of
    `1.0` when the makespan is zero.
-   **Theoretical speedup:** (W / `\max`{=tex}(L, `\lceil `{=tex}W/P
    `\rceil`{=tex})), where (P) is the configured core count. It is set
    to `1.0` if the lower-bound makespan is zero.

The theoretical makespan used here is the lower bound:

\[ T\_{`\min`{=tex}} = `\max`{=tex}`\left`{=tex}(L,
`\left`{=tex}`\lceil `{=tex}`\frac{W}{P}`{=tex}
`\right`{=tex}`\rceil`{=tex}`\right`{=tex}). \]

These metrics currently assume unit execution cost per firing because
`generateHuLevelSchedule` passes `\\_ -> 1` as the actor-cost function.

For an `EmptyGraph`, the generator places all actors (tagged once) in
the first core's sequence and leaves the remaining core sequences empty.
Metrics are `Nothing` in this case.

## 6. Unified Scheduling Interface

The public interface is implemented in `Compiler.SchedulerMain`.

### 6.1 Selecting a strategy

The strategy type is:

``` haskell
data SchedulingStrategy
  = Greedy
  | HuLevel Int
```

`Greedy` selects the single-core scheduler. `HuLevel numCores` selects
the Hu-level scheduler with the specified number of cores.

### 6.2 Generating a schedule

Use `generateSchedule` to generate a schedule:

``` haskell
generateSchedule :: SchedulingStrategy -> IRSystem -> Either String Schedule
```

Example:

``` haskell
case generateSchedule (HuLevel 4) irSystem of
  Left err       -> putStrLn ("Scheduling failed: " ++ err)
  Right schedule -> putStrLn (prettySchedule irSystem schedule)
```

For a greedy schedule:

``` haskell
case generateSchedule Greedy irSystem of
  Left err       -> putStrLn ("Scheduling failed: " ++ err)
  Right schedule -> putStrLn (prettySchedule irSystem schedule)
```

### 6.3 Pretty-printing a schedule

Use:

``` haskell
prettySchedule :: IRSystem -> Schedule -> String
```

The pretty-printer dispatches based on `schedStrategy` stored in the
`Schedule`. It calls `prettyGreedySchedule` for `Greedy` and
`prettyHuLevelSchedule` for `HuLevel`.

The greedy output includes the topology matrix, matrix rank,
nullspace/repetition-vector information, execution sequence, and buffer
sizes.

The Hu-level output includes the topology matrix, repetition vector, APG
vertex and edge counts, Hu-levels, per-core sequences, schedule metrics
when available, and buffer sizes.

## 7. Current Limitations and Implementation Notes
## **MAYBE REMOVE?**
The following points describe the current implementation and should be
considered when interpreting its output:

-   **Greedy is single-core.** It chooses the first runnable actor in
    actor-list order and does not optimize the schedule globally.
-   **Hu-level uses unit firing costs in schedule generation.** Although
    the internal list scheduler accepts an actor-cost function,
    `generateHuLevelSchedule` currently assigns every actor a cost of
    one.
-   **Hu-level affinity is actor-wide.** All instances of the same actor
    are pinned to the core chosen for its first scheduled instance.
-   **Hu-level is a priority-based list scheduler.** Hu-levels determine
    ready-task priority; the implementation should not be interpreted as
    guaranteeing a globally optimal schedule for arbitrary APGs.
-   **Multi-core buffer simulation is serialized by start time.** The
    current buffer calculation flattens firings ordered by start time
    and simulates that sequence. It is not a time-resolved simulation of
    simultaneous token production and consumption.
-   **Internal delay folding has a restricted shape.** The conversion of
    an internal delay expects exactly one incoming and one outgoing
    signal, with actor endpoints found in the actor list.
-   **The topology-matrix argument to APG construction is currently
    unused.** APG dependencies are built from the token simulation and
    edge rates.
-   **Empty-graph schedules are special cases.** Actors are tagged once
    and placed on the first schedule row; Hu-level metrics are not
    populated for this case.

Potential areas for future development include configurable actor
execution costs, alternative core-affinity policies, improved multi-core
buffer analysis, and additional scheduling strategies.