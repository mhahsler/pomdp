# Comparing MDP Solvers on a Gridworld

``` r

library(pomdp)
```

This article uses the gridworld helpers in **pomdp** ([Hahsler and
Cassandra 2025](#ref-Hahsler2025)),([Hahsler 2025](#ref-Hahsler2024)) to
animate how different solvers find a solution. It continues the
*Gridworlds in pomdp* vignette. We use the Dyna Maze from Chapter 8 in
([Sutton and Barto 2018](#ref-Sutton1998)).

``` r

x <- gridworld_maze_MDP(
                dim = c(6,9),
                start = "s(3,1)",
                goal = "s(1,9)",
                walls = c("s(2,3)", "s(3,3)", "s(4,3)",
                          "s(5,6)",
                          "s(1,8)", "s(2,8)", "s(3,8)"),
                goal_reward = 1,
                step_cost = 0,
                restart = TRUE,
                discount = 0.95,
                name = "Dyna Maze",
                )

x
#> MDP, list - Dyna Maze
#>   Discount factor: 0.95
#>   Horizon: Inf epochs
#>   Size: 47 states / 5 actions
#>   Start: s(3,1)
#> 
#>   List components: 'name', 'discount', 'horizon', 'states', 'actions',
#>     'transition_prob', 'reward', 'info', 'start'

gridworld_plot(x)
```

![](gridworld_solvers_files/figure-html/dyna-maze-.gif)

## Experimenting with Solvers

It is interesting to look how different solvers find a solution. We can
visualize how the policy and state values change after each iteration.
When `gifski` is installed, R Markdown combines the individual frames
into an animation. Otherwise, the vignette displays the final frame as a
static plot.

### Value Iteration

``` r

gridworld_animate(x, "value_iteration", n = 20, zlim = c(0, 1))
```

![](gridworld_solvers_files/figure-html/animate-vi-20-.gif)

It is easy to see how value iteration propagates value from the goal to
the start. In the following, we create animations for more solving
methods.

### Policy Iteration

``` r

gridworld_animate(x, "policy_iteration", n = 20, zlim = c(0, 1))
```

![](gridworld_solvers_files/figure-html/animate-policy-iteration-.gif)

### Q-Learning

``` r

gridworld_animate(x, "q_learning", n = 20, zlim = c(0, 1),  horizon = 100)
```

![](gridworld_solvers_files/figure-html/animate-q-learning-.gif)

### Sarsa

``` r

gridworld_animate(x, "sarsa", n = 20, zlim = c(0, 1), horizon = 100)
```

![](gridworld_solvers_files/figure-html/animate-sarsa-.gif)

### Expected Sarsa

``` r

gridworld_animate(x, "expected_sarsa", n = 20, zlim = c(0, 1), horizon = 100, alpha = 1)
```

![](gridworld_solvers_files/figure-html/animate-expected-sarsa-.gif)

## References

Hahsler, Michael. 2025. *Pomdp: Infrastructure for Partially Observable
Markov Decision Processes (POMDP)*. <https://github.com/mhahsler/pomdp>.

Hahsler, Michael, and Anthony R. Cassandra. 2025. “Pomdp: A
Computational Infrastructure for Partially Observable Markov Decision
Processes.” *The R Journal* 16 (2): 116–33.
<https://doi.org/10.32614/RJ-2024-021>.

Sutton, Richard S., and Andrew G. Barto. 2018. *Reinforcement Learning:
An Introduction*. Second. The MIT Press.
