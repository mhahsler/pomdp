# Calculate the Regret of a Policy

Calculates the regret of a policy relative to a benchmark policy.

## Usage

``` r
regret(policy, benchmark, start = NULL)
```

## Arguments

- policy:

  a solved POMDP containing the policy to calculate the regret for.

- benchmark:

  a solved POMDP with the (optimal) policy. Regret is calculated
  relative to this policy.

- start:

  the used start (belief) state. If NULL then the start (belief) state
  of the `benchmark` is used.

## Value

the regret as a difference of expected long-term rewards.

## Details

Regret is defined as \\V^{\pi^\*}(s_0) - V^{\pi}(s_0)\\ with \\V^\pi\\
representing the expected long-term state value (represented by the
value function) given the policy \\\pi\\ and the start state \\s_0\\.
For POMDPs the start state is the start belief \\b_0\\.

Note that for regret usually the optimal policy \\\pi^\*\\ is used as
the benchmark. Since the optimal policy may not be known, regret
relative to the best known policy can be used.

## See also

Other POMDP:
[`MDP2POMDP`](https://michael.hahsler.net/pomdp/reference/MDP2POMDP.md),
[`POMDP()`](https://michael.hahsler.net/pomdp/reference/POMDP.md),
[`accessors`](https://michael.hahsler.net/pomdp/reference/accessors.md),
[`actions()`](https://michael.hahsler.net/pomdp/reference/actions.md),
[`add_policy()`](https://michael.hahsler.net/pomdp/reference/add_policy.md),
[`plot_belief_space()`](https://michael.hahsler.net/pomdp/reference/plot_belief_space.md),
[`projection()`](https://michael.hahsler.net/pomdp/reference/projection.md),
[`reachable_and_absorbing`](https://michael.hahsler.net/pomdp/reference/reachable_and_absorbing.md),
[`sample_belief_space()`](https://michael.hahsler.net/pomdp/reference/sample_belief_space.md),
[`simulate_POMDP()`](https://michael.hahsler.net/pomdp/reference/simulate_POMDP.md),
[`solve_POMDP()`](https://michael.hahsler.net/pomdp/reference/solve_POMDP.md),
[`solve_SARSOP()`](https://michael.hahsler.net/pomdp/reference/solve_SARSOP.md),
[`transition_graph()`](https://michael.hahsler.net/pomdp/reference/transition_graph.md),
[`update_belief()`](https://michael.hahsler.net/pomdp/reference/update_belief.md),
[`value_function()`](https://michael.hahsler.net/pomdp/reference/value_function.md),
[`write_POMDP()`](https://michael.hahsler.net/pomdp/reference/write_POMDP.md)

Other MDP:
[`MDP()`](https://michael.hahsler.net/pomdp/reference/MDP.md),
[`MDP2POMDP`](https://michael.hahsler.net/pomdp/reference/MDP2POMDP.md),
[`MDP_policy_functions`](https://michael.hahsler.net/pomdp/reference/MDP_policy_functions.md),
[`accessors`](https://michael.hahsler.net/pomdp/reference/accessors.md),
[`actions()`](https://michael.hahsler.net/pomdp/reference/actions.md),
[`add_policy()`](https://michael.hahsler.net/pomdp/reference/add_policy.md),
[`gridworld`](https://michael.hahsler.net/pomdp/reference/gridworld.md),
[`reachable_and_absorbing`](https://michael.hahsler.net/pomdp/reference/reachable_and_absorbing.md),
[`simulate_MDP()`](https://michael.hahsler.net/pomdp/reference/simulate_MDP.md),
[`solve_MDP()`](https://michael.hahsler.net/pomdp/reference/solve_MDP.md),
[`transition_graph()`](https://michael.hahsler.net/pomdp/reference/transition_graph.md),
[`value_function()`](https://michael.hahsler.net/pomdp/reference/value_function.md)

## Author

Michael Hahsler

## Examples

``` r
data(Tiger)

sol_optimal <- solve_POMDP(Tiger)
sol_optimal
#> POMDP, list - Tiger Problem
#>   Discount factor: 0.75
#>   Horizon: Inf epochs
#>   Size: 2 states / 3 actions / 2 obs.
#>   Start: uniform
#>   Solved:
#>     Method: ‘grid’
#>     Solution converged: TRUE
#>     # of alpha vectors: 5
#>     Total expected reward: 1.933439
#> 
#>   List components: ‘name’, ‘discount’, ‘horizon’, ‘states’, ‘actions’,
#>     ‘observations’, ‘transition_prob’, ‘observation_prob’, ‘reward’,
#>     ‘start’, ‘info’, ‘solution’

# perform exact value iteration for 10 epochs
sol_quick <- solve_POMDP(Tiger, method = "enum", horizon = 10)
sol_quick
#> POMDP, list - Tiger Problem
#>   Discount factor: 0.75
#>   Horizon: 10 epochs
#>   Size: 2 states / 3 actions / 2 obs.
#>   Start: uniform
#>   Solved:
#>     Method: ‘enum’
#>     Solution converged: FALSE
#>     # of alpha vectors: 160
#>     Total expected reward: 1.661560
#> 
#>   List components: ‘name’, ‘discount’, ‘horizon’, ‘states’, ‘actions’,
#>     ‘observations’, ‘transition_prob’, ‘observation_prob’, ‘reward’,
#>     ‘start’, ‘info’, ‘solution’

regret(sol_quick, benchmark = sol_optimal)
#> [1] 0.2718789
```
