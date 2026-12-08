
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ecowave

<!-- badges: start -->

<!-- badges: end -->

## Overview

**ecowave** is an R package for simulating and analyzing the population
dynamics of ecotones—zones of transition between neighboring ecosystems.
The package implements integrodifference equations (IDEs) in which
populations spread as traveling waves that collide to form ecotones. A
suite of common population growth models and dispersal kernels are
provided for one- and two-species cases. Users can also define their own
models and kernels for any number of species. Methods are provided for
inspecting, plotting, and analyzing simulation results.

## Installation

Install **ecowave** from GitHub:

``` r
# install.packages("pak")
pak::pkg_install("kthayashi/ecowave")
```

## Usage

``` r
library(ecowave)
```

Start by specifying (1) a population growth model, $G(N_t(y))$, that
describes local population growth at node $y$ and (2) a dispersal
kernel, $K(x, y)$, that gives the probability of dispersal from node $y$
to $x$. Together, these functions describe how populations grow and
disperse across the spatial domain as represented by an
integrodifference equation (IDE) of the general form:

$$
N_{t+1}(x) = \int K(x, y) \ G(N_t(y)) \ dy
$$

Here, let’s use the classical Beverton-Holt model with one species:

``` r
(model <- beverton_holt(1))
#> N[t + 1] = lambda * N[t]/(1 + alpha * N[t])
```

and a normal (or Gaussian) dispersal kernel:

``` r
(kernel <- normal())
#> K(x) = dnorm(x, mean = 0, sd = sigma)
```

Next, define the spatial domain in terms of its extent (`diam`) and the
number of `nodes`:

``` r
diam <- 50
nodes <- 2^10 + 1
```

Simulate an IDE comprised of our `model` and `kernel` with (optional)
custom parameters:

``` r
sim1 <- sim_IDE(
  model = model,
  kernel = kernel,
  params_model = list(lambda = 1.2, alpha = 0.2),
  params_kernel = list(sigma = 0.2),
  diam = diam,
  nodes = nodes,
  init = list(N = c(1, rep(0, nodes - 1))),
  iter = 300
)
```

``` r
print(sim1)
#> 
#> Simulation of class ecowave_sim_IDE
#> 
#>       Model: Beverton-Holt
#>      Kernel: Normal
#>    Diameter: 50
#>       Nodes: 1025
#>  Iterations: 300
#> 
#>         $ x: num [1:1025] -25 -25 -24.9 -24.9 -24.8 ...
#>         $ y:
#>          ..$ N: num [1:301, 1:1025] 1 0.0974 0.0463 0.0313 0.0247 ...
```

Plot simulation results at select time points:

``` r
plot(sim1, t = c(100, 200, 300), legend = TRUE)
```

<img src="man/figures/README-plot-sim1-1.png" alt="" width="80%" style="display: block; margin: auto;" />

Users can simulate different combinations of population growth models
and dispersal kernels (including user-defined models and kernels) for
different numbers of species. For example:

``` r
sim2 <- sim_IDE(
  model = ricker(2),
  kernel = list(N1 = normal(), N2 = exponential()),
  params_kernel = list(N1 = list(sigma = 0.2), N2 = list(lambda = 5)),
  diam = diam,
  nodes = nodes,
  init = list(N1 = c(1, rep(0, nodes - 1)), N2 = c(rep(0, nodes - 1), 1)),
  iter = 300
)
```

``` r
print(sim2)
#> 
#> Simulation of class ecowave_sim_IDE
#> 
#>       Model: Ricker
#>      Kernel: Normal, Exponential
#>    Diameter: 50
#>       Nodes: 1025
#>  Iterations: 300
#> 
#>         $ x: num [1:1025] -25 -25 -24.9 -24.9 -24.8 ...
#>         $ y:
#>          ..$ N1: num [1:301, 1:1025] 1 0.1102 0.0549 0.0388 0.032 ...
#>          ..$ N2: num [1:301, 1:1025] 0 0 0 0 0 0 0 0 0 0 ...
```

``` r
plot(sim2, t = c(100, 200, 300), legend = TRUE)
```

<img src="man/figures/README-plot-sim2-1.png" alt="" width="80%" style="display: block; margin: auto;" />
