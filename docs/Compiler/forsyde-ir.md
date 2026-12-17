# ForSyDe IR Documentation
The ForSyDe IR can be found in the file `src/ForSyDeIR.hs`. The defined data types for the IR in Haskell are provided below.
```haskell
data IRId
  = IRVar Var
  | IRString String
  | Empty

data ActorType
  = Actor11
  | Actor12
  ...
  | Actor44

data IRConstructor
  = IRDelay IRId [DataLiteral] (IRId, IRId)
  | IRActor IRId ActorType IRId ([IRId], [IRId])

data IRSignal = IRSignal String DataType (String, Int) (String, Int)

data IRFunction = IRFunction IRId (Maybe CoreExpr) ([DataType], [DataType])

data IRSystem = IRSystem ([IRId], [IRId]) [IRConstructor] [IRSignal] [IRFunction]
```

## Pretty Printing
The pretty printing for the ForSyDe IR is also defined under `src/ForSyDeIR.hs`. A summary is provided below. Note that whitespace should be ignored. The pretty printing for `ActorType` is the same as the type it represents.
- `constructor`: `IRDelay(delayId, {Literal_type x}, { tokens })`, `IRActor(actorID, actorType, functionId)`
- `signal`: `IRSignal(signalId, type ,(sourceId, sourceRate), (targetId, targetRate))`
- `function`: `IRFunction(functionId, [ function ], ([Type], [Type]))`
- `system`: `IRSystem(({ inputIds }, { outputIds }), { constructors }, { signals }, { functions } )`

## Naming Convention
The naming convention of the ForSyDe IR data types is to just use the umbrella term provided by the ForSyDe Shallow documentation and prefix `IR`. Make sure to use upper camel case.
