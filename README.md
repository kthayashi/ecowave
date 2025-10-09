
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ecowave

<!-- badges: start -->

<!-- badges: end -->

## Overview

ecowave is an R package for simulating and analyzing ecological
invasions and ecotones using integrodifference equations (IDEs), in
which population spread manifests as traveling waves. A handful of
population growth models and dispersal kernels are provided, with
support for single- and two-species cases. Users can also define and use
their own models and kernels. Methods are provided for inspecting,
plotting, and analyzing simulation results.

## Installation

Install ecowave from GitHub:

``` r
# install.packages("pak")
pak::pkg_install("kthayashi/ecowave")
```

## Usage

``` r
library(ecowave)
```

We start by specifying a population growth model and a dispersal kernel,
which together describe how populations grow locally and disperse across
the spatial domain as described by an integrodifference equation of the
general form:

$$
N_{t+1}(x) = \int K(x - y) \ G(N_t(y)) \ dy
$$

where $K$ is a dispersal kernel that gives the probability of dispersing
from node $y$ to node $x$, and $G$ is a growth function that describes
local population growth at node $y$.

Here, let’s use the classical single-species Beverton-Holt growth
function:

``` r
(model <- beverton_holt(1))
#> N = lambda * N/(1 + alpha * N)
```

and a normal (or Gaussian) dispersal kernel:

``` r
(kernel <- normal())
#> stats::dnorm(x, mean = 0, sd = sd)
```

To simulate spatial population dynamics, we supply our `model` and
`kernel` to `simulate_IDE()` along with (optional) custom parameter
values and configurations:

``` r
sim1 <- simulate_IDE(
  model = model,
  kernel = kernel,
  params_model = list(lambda = 1.1, alpha = 0.2),
  params_kernel = list(sd = 0.5),
  iterations = 200
)
```

The simulation output is comprised of numerical simulation results and
metadata:

``` r
print(sim1)
#> 
#> Simulation of class ecowave_sim_IDE 
#> 
#>       Model: beverton_holt (1 species) 
#>      Kernel: normal 
#>       Nodes: 1025 
#>  Iterations: 200 
#> 
#>     Results: 
#>      $ N: num [1:201, 1:1025] 1 0.1736 0.0772 0.0481 0.0349 ...
```

We can plot the simulation results at select time steps as:

``` r
plot(sim1, t = c(50, 100, 150, 200), legend = TRUE)
```

<img src="man/figures/README-plot-sim1-1.png" width="100%" />

We can also calculate the traveling wave speed between two time steps
as:

``` r
wave_speed(sim1, from = 190, to = 200)
#> [1]        NA 0.2099609
```

where the first element is the wave speed for the left wave edge (`NA`
here because the wave is truncated) and the second element is the wave
speed for the right wave edge (expanding here).

This workflow can accommodate different population growth models (e.g.,
Beverton-Holt vs. Ricker), dispersal kernels (e.g., normal
vs. exponential), and numbers of species (i.e., one or two). For
example:

``` r
sim2 <- simulate_IDE(
  model = ricker(2),
  kernel = exponential(),
  params_model = NULL, # use default model parameters
  params_kernel = list(rate = 2),
  iterations = 200
)

print(sim2)
#> 
#> Simulation of class ecowave_sim_IDE 
#> 
#>       Model: ricker (2 species) 
#>      Kernel: exponential, exponential 
#>       Nodes: 1025 
#>  Iterations: 200 
#> 
#>     Results: 
#>      $ N1: num [1:201, 1:1025] 1 0.2291 0.1019 0.0663 0.0521 ...
#>      $ N2: num [1:201, 1:1025] 0 0 0 0 0 0 0 0 0 0 ...

plot(sim2, t = c(100, 150), legend = TRUE)
```

<img src="man/figures/README-plot-sim2-1.png" width="100%" />

``` r
# Wave speed for species 1 (red)
wave_speed(sim2, from = 100, to = 150, sp = 1)
#> [1]        NA 0.1181641

# Wave speed for species 2 (blue)
wave_speed(sim2, from = 100, to = 150, sp = 2)
#> [1] -0.05761719          NA
```
