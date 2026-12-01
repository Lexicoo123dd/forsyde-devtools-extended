# Visualiser User Guide

## Open a diagram

Install the ForSyDe DevTools language server, the ForSyDe VS Code extension,
and the KLighD Diagrams extension as described in the [project README](../README.md).
Open a supported ForSyDe model in VS Code, for example
`examples/model/SDF_example_002.hs`. If the diagram does not open automatically,
right-click in the source editor and select **Open in Diagram**.

## Read the diagram

Actors and delays appear as nodes; signals appear as connections. When schedule
analysis succeeds, the diagram shows **Schedulable**, the actor firing order,
and buffer sizes on the relevant signals. An actor can appear more than once
in the firing order. If scheduling fails, the diagram shows **Unschedulable**
and the reported reason.

## Diagram options

Open the **Options** panel beside the diagram to change these checkboxes. All
three are enabled by default.

| Option | Effect |
| --- | --- |
| Show firing order | Show or hide the actor firing order when scheduling succeeds. |
| Diagram to source | Enable or disable selecting the associated source when a diagram element is selected. |
| Source to diagram | Enable or disable highlighting diagram elements when names are selected in the source. |

The schedulability result remains visible when the firing order is hidden.
Hiding the order also does not hide buffer sizes.

## Navigate between source and diagram

- **Diagram to source:** select an actor or another element with an associated
  source location. VS Code selects the corresponding source code. The source
  file can be opened if it is not already visible.
- **Source to diagram:** select text containing an actor or signal name in the
  model. Matching elements in the diagram are highlighted. Selecting part of a
  name is sufficient; selecting multiple names can highlight multiple elements.
  An empty selection clears the diagram selection. This matches identifier
  text, so the same name elsewhere in the source can also match an element.

Use the corresponding checkbox in **Options** to turn either direction off.

## Troubleshooting

If the diagram is blank, check the KLighD settings in the diagram's cog-wheel:
enable **Debug Options**, then **Client Layout** near the bottom of the list.

![Location of Debug Options](klighd-debug.png)
![Location of Client Layout](klighd-client-layout.png)

If the diagram is missing or outdated, or **Current synthesis** is empty, use
**Developer: Reload Window** from the VS Code command palette. For details,
select **ForSyDe DevTools LSP** in the Output panel. If the language server
cannot find ForSyDe Shallow, check the [installation instructions](../README.md).
