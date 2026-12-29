# A POMDP Maze Gridworld with Perceptual Aliasing

``` r

library(pomdp)
```

## Introduction

The gridworld helpers in **pomdp** ([Hahsler and Cassandra
2025](#ref-Hahsler2025)) create gridworld MDPs, but gridworlds become
more interesting as POMDPs: an agent that cannot see where it is has to
decide based on what it senses. This vignette defines such a maze,
solves it, and explains how to read the resulting policy. The maze is
the 4x3 world from Russell and Norvig ([2021](#ref-Russell2021)) with
slippery moves and a pit next to the goal. Solving uses the finite-grid
method from pomdp-solve ([Cassandra 2015](#ref-Cassandra2015)), and the
policy concepts follow Kaelbling et al. ([1998](#ref-Kaelbling1998)).

## Defining the maze

[`gridworld_init()`](https://michael.hahsler.net/pomdp/reference/gridworld.md)
provides the states, the actions (`"up"`, `"right"`, `"down"`,
`"left"`), and a deterministic transition function. The maze has one
wall, an absorbing goal (reward +1), and an absorbing pit (reward -1).
Every other step costs 0.04.

``` r

dim   <- c(3, 4)
walls <- "s(2,2)"
goal  <- "s(1,4)"
pit   <- "s(2,4)"

gw <- gridworld_init(
  dim,
  unreachable_states = walls,
  absorbing_states   = c(goal, pit),
  labels = list("s(1,4)" = "Goal", "s(2,4)" = "Pit")
)
```

**Slippery moves.** The agent moves in the intended direction with
probability 0.8 and slips to each of the two perpendicular directions
with probability 0.1. A move into a wall or the border leaves the agent
in place.

``` r

side <- function(a)
  switch(a, up = , down = c("left", "right"), left = , right = c("up", "down"))

trans <- function(action, start.state, end.state) {
  if (start.state %in% c(goal, pit))
    return(as.integer(end.state == start.state))
  
  0.8 * gw$transition_prob(action,          start.state, end.state) +
  0.1 * gw$transition_prob(side(action)[1], start.state, end.state) +
  0.1 * gw$transition_prob(side(action)[2], start.state, end.state)
}
```

**Perceptual aliasing.** The agent cannot observe its position. It only
senses which of its four sides are blocked by the border or a wall (for
example `"ul"` means up and left are blocked). Different cells give the
same observation, so the observation does not identify the state. In the
goal and the pit, the agent observes `"goal"` and `"pit"`.

``` r

blocked <- function(s) {
  rc <- gridworld_s2rc(s)
  nb <- list(up = rc + c(-1, 0), right = rc + c(0, 1),
             down = rc + c(1, 0), left = rc + c(0, -1))
  vapply(nb, function(p) !(gridworld_rc2s(p) %in% gw$states), logical(1))
}

obs_of <- function(s) {
  if (s == goal) return("goal")
  if (s == pit)  return("pit")
  b <- blocked(s)
  if (!any(b)) "open" else paste(substr(names(b)[b], 1, 1), collapse = "")
}

obs_labels <- unique(vapply(gw$states, obs_of, character(1)))
table(vapply(gw$states, obs_of, character(1)))
#> 
#>    d   dl goal    l  pit   rd   rl    u   ud   ul 
#>    1    1    1    1    1    1    1    1    2    1
```

For example, the observation `"ud"` (blocked above and below) is made in
several cells, and the agent has to use its history to tell them apart.

**The POMDP.** The agent starts in a uniformly random non-terminal cell.

``` r

maze <- POMDP(
  states           = gw$states,
  actions          = gw$actions,
  observations     = obs_labels,
  transition_prob  = trans,
  observation_prob = function(action, end.state, observation)
                       as.integer(obs_of(end.state) == observation),
  reward = rbind(
    R_(value = -0.04),
    R_(end.state = goal, value = 1),
    R_(end.state = pit,  value = -1),
    R_(start.state = goal, value = 0),
    R_(start.state = pit,  value = 0)
  ),
  discount = 0.95,
  start    = setdiff(gw$states, c(goal, pit)),
  info     = gw$info,
  name     = "4x3 maze"
)

# convert the R functions to matrices (needed for fast simulation)
maze <- normalize_POMDP(maze)
```

## Showing the maze

[`gridworld_plot()`](https://michael.hahsler.net/pomdp/reference/gridworld.md)
shows the empty maze. With `states = TRUE`, the state names
`s(<row>,<col>)` are added. These are the names used in the policy table
below.

``` r

gridworld_plot(maze, states = TRUE)
```

![](pomdp_maze_files/figure-html/plot-maze-1.png)

## Solving the POMDP

``` r

sol <- solve_POMDP(maze, method = "grid", parameter = list(fg_points = 100))
sol
#> POMDP, list - 4x3 maze
#>   Discount factor: 0.95
#>   Horizon: Inf epochs
#>   Size: 11 states / 4 actions / 10 obs.
#>   Start: s(1,1), s(2,1), s(3,1), s(1,2), s(3,2), s(1,3), s(2,3), s(3,3), s(3...
#>   Solved:
#>     Method: 'grid'
#>     Solution converged: TRUE
#>     # of alpha vectors: 5
#>     Total expected reward: 0.533225
#> 
#>   List components: 'name', 'discount', 'horizon', 'states', 'actions',
#>     'observations', 'transition_prob', 'observation_prob', 'reward',
#>     'start', 'info', 'solution'
```

## Interpreting the policy

A POMDP policy cannot be a table of states to actions, because the agent
does not know the state. The agent maintains a **belief** \\b\\, a
probability distribution over the states, and the policy maps beliefs to
actions. The finite-grid solution represents the value function by a set
of **alpha vectors**. Each row of the policy table is one alpha vector:
its entries are the expected long-term reward when starting in each
state, and `action` is the action that goes with it.

``` r

policy(sol)
#>      s(1,1)    s(2,1)    s(3,1)    s(1,2)    s(3,2)    s(1,3)     s(2,3)
#> 1 0.6378624 0.5571208 0.4738298 0.6289316 0.4489232 0.5884310  0.5859246
#> 2 0.6378624 0.5571208 0.4738298 0.6680627 0.4463930 0.7449554  0.5859246
#> 3 0.6378624 0.6289316 0.5310892 0.5961994 0.4007402 0.8400052  0.6411676
#> 4 0.6574280 0.6289316 0.5298241 0.7527238 0.3906195 0.8595707  0.6411676
#> 5 0.7229403 0.5571208 0.4012628 0.8348848 0.4356064 0.9424430 -0.6693628
#>      s(3,3)        s(1,4)        s(2,4)     s(3,4) action
#> 1 0.4111977 -1.985562e-08 -1.985562e-08  0.2838024   left
#> 2 0.4010769 -1.985562e-08 -1.985562e-08  0.2838024   left
#> 3 0.5168963 -1.985562e-08 -1.985562e-08 -0.7319336     up
#> 4 0.5156312 -1.985562e-08 -1.985562e-08 -0.7319336     up
#> 5 0.2857059 -1.985562e-08 -1.985562e-08  0.1066511  right
```

For a belief \\b\\, the expected reward of an alpha vector \\\alpha\\ is
\\b \cdot \alpha\\. The agent takes the action of the alpha vector with
the largest value. For example, with the agent known to be in `s(3,1)`
(the bottom left corner) the best action is:

``` r

b <- structure(rep(0, length(maze$states)), names = maze$states)
b["s(3,1)"] <- 1
optimal_action(sol, belief = b)
#> [1] up
#> Levels: up right down left

# and under the initial (uniform) belief
optimal_action(sol)
#> [1] left
#> Levels: up right down left
```

The **value function** is the upper surface of the alpha vectors: the
expected reward as a function of the belief. It lives in a belief space
with one dimension per state, so we project it onto the belief line
between two states, `s(1,3)` (next to the goal) and `s(2,3)` (next to
the pit). All other states have belief 0.

``` r

plot_value_function(sol, projection = c("s(1,3)", "s(2,3)"))
```

![](pomdp_maze_files/figure-html/value-function-1.png)

Each line is one alpha vector. The action `right` (orange) is the best
choice only when the agent is almost sure that it is at `s(1,3)`, where
it reaches the goal. As the belief shifts toward `s(2,3)`, moving right
risks the pit, and its value drops below zero. The other lines are
flatter: `up` is the safe choice when the agent is unsure.

The **policy graph** shows what the agent does over time.

``` r

# The layout is random, so we set a seed. Drawing outside the plot region
# (xpd = NA) and a margin keep the labels of self-loops from being cut off.
set.seed(1)
op <- par(xpd = NA)
plot_policy_graph(sol, margin = 0.2)
```

![](pomdp_maze_files/figure-html/policy-graph-1.png)

``` r

par(op)
```

- Each **node** is an alpha vector with its action written inside. The
  pie chart shows a typical belief for which the node is optimal, so you
  see which states the agent considers likely in that node.
- Each **edge** is labeled with the observations that lead from a node
  to the next node after the action is executed. The agent only needs to
  remember its current node, not the whole history.
- Start at the node for the initial belief, execute its action, make an
  observation, and follow the matching edge. Repeating this gives the
  agent’s behavior.

The same graph is available as a table. Each row is a node with its
action, and the other columns give the next node for each observation.

``` r

sol$solution$pg[[1]]
#>   node action ul rl dl ud u l d goal pit rd
#> 1    1   left  5  3  3  1 5 3 3    1   1  1
#> 2    2   left  5  3  3  5 5 3 3    1   1  1
#> 3    3     up  5  3  3  1 5 3 3    1   1  1
#> 4    4     up  5  3  3  5 5 3 3    1   1  1
#> 5    5  right  5  3  3  5 5 3 3    1   1  1
```

The initial node is 2. Reading the table gives the policy:

- With the uniform initial belief, the agent first moves `left`.
- After that, the agent mostly reacts to the current observation:
  - wall above (`u`, `ul`) or only above and below (`ud`): move `right`.
  - wall on the left or below (`l`, `d`, `dl`, `rl`): move `up`.
  - wall to the right and below (`rd`, the bottom right corner): move
    `left`, away from the pit.
- The observations `goal` and `pit` end the episode, so the next action
  does not matter.

Because the agent cannot tell cells with the same observation apart, it
follows these simple rules instead of a route that depends on its exact
position. This also copes with slips: an unintended move only changes
the next observation, and the agent reacts to that.

## Simulating the agent

We simulate 1000 episodes and report the average discounted reward.

``` r

set.seed(2026)
sim <- simulate_POMDP(sol, n = 1000, horizon = 50)
sim$avg_reward
#> [1] 0.5357717
```

This can be compared with the expected reward under the initial belief
given by the solution:

``` r

reward(sol)
#> [1] 0.5332253
```

## Comparing solution methods

So far we used the finite-grid method, which approximates the value
function using a fixed set of belief points. Incremental pruning
([Cassandra et al. 1997](#ref-Cassandra1997); [Zhang and Liu
1996](#ref-Zhang1996)) is an exact dynamic programming method. It
computes all alpha vectors that are optimal for some belief and stops
when the value function changes less than a tolerance. It does not
depend on a belief grid, but it becomes expensive for larger problems
and can therefore only be used for tiny examples. We solve the maze with
both methods and time them.

``` r

time_grid <- system.time(
  sol_grid <- solve_POMDP(maze, method = "grid", parameter = list(fg_points = 5000))
)[["elapsed"]]

time_ip <- system.time(
  sol_ip <- solve_POMDP(maze, method = "incprune")
)[["elapsed"]]
```

The following table compares the two solutions. The simulation uses the
same seed for both methods.

``` r

sim_reward <- function(sol) {
  set.seed(2026)
  simulate_POMDP(sol, n = 1000, horizon = 50)$avg_reward
}

data.frame(
  method = c("grid", "incprune"),
  seconds = c(time_grid, time_ip),
  alpha_vectors = c(nrow(policy(sol_grid)), nrow(policy(sol_ip))),
  expected_reward = c(reward(sol_grid), reward(sol_ip)),
  simulated_reward = c(sim_reward(sol_grid), sim_reward(sol_ip))
)
#>     method seconds alpha_vectors expected_reward simulated_reward
#> 1     grid   0.383             5       0.5332253        0.5357717
#> 2 incprune   0.084             8       0.5332254        0.5357717
```

Incremental pruning keeps more alpha vectors because it does not skip
any that are optimal for some belief. Its policy graph is therefore
larger. It basically keeps track of the actual state.

``` r

set.seed(1)
op <- par(xpd = NA)
plot_policy_graph(sol_ip, margin = 0.2)
```

![](pomdp_maze_files/figure-html/policy-graph-incprune-1.png)

``` r

par(op)
```

To see whether the two policies differ, we compare them on 1000 random
beliefs. For each belief, we find the optimal action and the value (the
largest expected reward over the alpha vectors) for each solution.

``` r

set.seed(1)
B <- sample_belief_space(maze, n = 1000)

best_action <- function(sol, B)
  apply(B, 1, function(b) as.character(optimal_action(sol, belief = b)))

best_value <- function(sol, B)
  apply(B, 1, function(b) max(as.matrix(policy(sol)[, maze$states]) %*% b))

a_grid <- best_action(sol_grid, B)
a_ip   <- best_action(sol_ip, B)

# actions chosen by each method
table(grid = a_grid, incprune = a_ip)
#>        incprune
#> grid    down left right  up
#>   left     5  566     0   0
#>   right    1    0    83   0
#>   up       0    0     0 345

# the same action is chosen for this share of the beliefs
mean(a_grid == a_ip)
#> [1] 0.994

# value gained by the exact method (positive means incprune is better)
summary(best_value(sol_ip, B) - best_value(sol_grid, B))
#>      Min.   1st Qu.    Median      Mean   3rd Qu.      Max. 
#> 1.990e-08 1.990e-08 1.990e-08 1.814e-05 1.990e-08 5.679e-03
```

For this maze, the two methods choose the same action for nearly all
beliefs and their values are almost identical. The finite-grid method
found an almost optimal policy with fewer alpha vectors. Incremental
pruning is exact, but its cost grows quickly with the number of states,
actions, and observations. A reasonable approach is to use an exact
method when the problem is small enough and to use the finite-grid
method (or another approximate method) otherwise.

## References

Cassandra, Anthony R. 2015. *The POMDP Page*. <https://www.pomdp.org>.

Cassandra, Anthony R., Michael L. Littman, and Nevin Lianwen Zhang.
1997. “Incremental Pruning: A Simple, Fast, Exact Method for Partially
Observable Markov Decision Processes.” *UAI’97: Proceedings of the
Thirteenth Conference on Uncertainty in Artificial Intelligence*,
54--61.

Hahsler, Michael, and Anthony R. Cassandra. 2025. “Pomdp: A
Computational Infrastructure for Partially Observable Markov Decision
Processes.” *The R Journal* 16 (2): 116–33.
<https://doi.org/10.32614/RJ-2024-021>.

Kaelbling, Leslie Pack, Michael L. Littman, and Anthony R. Cassandra.
1998. “Planning and Acting in Partially Observable Stochastic Domains.”
*Artificial Intelligence* 101 (1): 99–134.
<https://doi.org/10.1016/S0004-3702(98)00023-X>.

Russell, Stuart, and Peter Norvig. 2021. *Artificial Intelligence: A
Modern Approach*. 4th ed. Pearson.

Zhang, Nevin L., and Wenju Liu. 1996. *Planning in Stochastic Domains:
Problem Characteristics and Approximation*. HKUST-CS96-31. Hong Kong
University.
