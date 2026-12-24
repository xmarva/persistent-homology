# Original Wolfram Language sketch

Kept for reference. It does not run as it is:

- `Main.wl` loads `SimplicialComplex.wl`, but the file is called `SimplicalComplex.wl`, and
  `Visualization.wl` was never added.
- `ComputeBoundaryOperator` looks for vertices as `{v}` in a list of plain numbers, so the
  boundary of every edge is zero and Betti numbers are wrong.
- `ComputePersistentHomology` handles each scale on its own and uses column numbers as birth
  times, so its diagrams are not persistence diagrams.
