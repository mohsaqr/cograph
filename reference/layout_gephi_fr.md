# Gephi Fruchterman-Reingold Layout

Computes node positions with the Fruchterman-Reingold layout as it is
implemented in Gephi (class
`org.gephi.layout.plugin.fruchterman.FruchtermanReingold`). Every pass
applies the same forces, constants and displacement limit as one pass of
Gephi's `goAlgo()`, so the same starting positions and the same number
of passes give Gephi's coordinates.

## Usage

``` r
layout_gephi_fr(
  network,
  area = 10000,
  gravity = 10,
  speed = 1,
  iterations = NULL,
  tolerance = 0.001,
  max_iterations = 50000,
  seed = NULL,
  initial = NULL,
  ...
)
```

## Arguments

- network:

  A `CographNetwork` or `cograph_network` object.

- area:

  Area parameter of Gephi (default: 10000). A larger area spreads the
  nodes further apart.

- gravity:

  Strength of the pull toward the origin (default: 10, as in Gephi).

- speed:

  Speed parameter of Gephi (default: 1). Larger values take larger
  steps. Values well above 1 make the nodes oscillate instead of coming
  to rest.

- iterations:

  Number of passes to run. NULL (default) runs until the layout has come
  to rest (see `tolerance`) or `max_iterations` is reached.

- tolerance:

  Largest distance, in layout units, that any node may move in one pass
  for the layout to count as at rest (default: 0.001). Used only when
  `iterations` is NULL.

- max_iterations:

  Upper limit on the number of passes when `iterations` is NULL
  (default: 50000).

- seed:

  Random seed for the random starting positions. NULL (default) uses the
  current random state. When a seed is given, the caller's random state
  is restored on exit.

- initial:

  Optional starting positions in layout units, a matrix with two columns
  or a data frame with columns `x` and `y`, one row per node. NULL
  (default) draws each coordinate uniformly from \\\[-490, 510\]\\, the
  range Gephi uses when it gives nodes a random position.

- ...:

  Additional arguments. `niter`, the earlier name of `iterations`, is
  still accepted; anything else is ignored.

## Value

A data frame with columns `x` and `y` and one row per node, in Gephi's
layout units (not rescaled). The attribute `iterations` holds the number
of passes that were run and the attribute `converged` is TRUE when the
last pass moved no node more than `tolerance`.

A warning of class `cograph_layout_not_converged` is raised when
`iterations` is NULL and the layout has not come to rest after
`max_iterations` passes. Invalid arguments raise an error of class
`cograph_bad_layout_input`.

## Details

One pass moves every node once. With \\n\\ nodes, the ideal distance is
\\k = \sqrt{10000 \cdot area / (1 + n)}\\.

- Repulsion: every pair of nodes at distance \\d\\ is pushed apart with
  force \\k^2 / d\\.

- Attraction: the two ends of every edge are pulled together with force
  \\d^2 / k\\. Edge weights are not used. Every edge counts once, so a
  pair of nodes joined in both directions is pulled twice. Self-loops
  have no effect.

- Gravity: every node is pulled toward the origin with force \\0.01 \\ k
  \cdot gravity \cdot d\\, where \\d\\ is its distance from the origin.
  Gravity is what keeps the components of a disconnected network close
  to one another.

- The summed force is multiplied by \\speed / 800\\ and the node moves
  by that amount, but never further than \\\sqrt{10000 \cdot area} / 10
  \cdot speed / 800\\ in one pass (1.25 units with the default
  settings).

As in Gephi, a node that lies exactly on the origin does not move, and
two nodes at exactly the same position do not repel each other.

Gephi runs the passes until the user stops the layout. Here the passes
run until no node moves more than `tolerance` in one pass, which is the
state a Gephi user sees when the layout has come to rest. Set
`iterations` to run a fixed number of passes instead.

Gephi stores coordinates as 32-bit numbers and R as 64-bit numbers, so
coordinates agree with Gephi to about six significant digits after a few
passes; the difference grows slowly with the number of passes.

The layout needs no other package. Each pass handles all pairs of nodes,
so the time per pass grows with the square of the number of nodes, and a
layout usually needs between 10000 and 50000 passes to come to rest:
about one second for 50 nodes, a few seconds for 100 and a minute or
more for 400. For a large network, set `iterations` to accept an earlier
state, as a Gephi user does by stopping the layout.

## References

Fruchterman, T. M. J., & Reingold, E. M. (1991). Graph drawing by
force-directed placement. *Software: Practice and Experience*, 21(11),
1129-1164.
[doi:10.1002/spe.4380211102](https://doi.org/10.1002/spe.4380211102)

Bastian, M., Heymann, S., & Jacomy, M. (2009). Gephi: An open source
software for exploring and manipulating networks. *Proceedings of the
International AAAI Conference on Web and Social Media*, 3(1), 361-362.
[doi:10.1609/icwsm.v3i1.13937](https://doi.org/10.1609/icwsm.v3i1.13937)

## See also

[`layout_spring`](https://sonsoles.me/cograph/reference/layout_spring.md)

## Examples

``` r
layout_gephi_fr(CographNetwork$new(regulation_net), seed = 42)
#>             x          y
#> 1   381.53241 -171.10453
#> 2   368.50423  138.70805
#> 3  -380.68259  169.51354
#> 4   126.00635 -396.63699
#> 5  -177.16149 -350.72895
#> 6  -126.73515  396.61753
#> 7   177.65991  352.20252
#> 8  -370.01235 -139.22570
#> 9    88.35350  -95.05106
#> 10  -87.46482   95.70560
```
