---
layout: post
title:  Bipartite matching
date: 2026-12-13
tag: 
   - Simulations
description: I play around with 10 people having to be allocated a colour each out of 15 possible colours, if they are allowed to express a preference for a small number of colours. As people's preferences for a few colours are more concentrated it gets much harder to find a solution.
image: /img/0337-bar-chart.svg
socialimage: https://freerangestats.info/img/0337-bar-chart.png
category: R
---

My partner was working on a project for her family that would involve each of 10 people being assigned a colour out of 30 possible colours. She proposed to ask each person for their four top preferences, sequenced one to four, and we wondered "is four enough preferences to be reasonably confident of a solution where everyone gets one of their preferred colours"?

Now, it's easy to see that we can't guarantee a solution, because at the extreme each of the 10 people might choose the exact same four colours, say if there were something uniquely attractive about those colours. Extending from this, the only guarantee would be if each person was asked to specify 10 colours, and there are indeed 10 colours acceptable to each person. This is basically Hall's quirkily-named [marriage theorem](https://en.wikipedia.org/wiki/Hall%27s_marriage_theorem). 

But as a pragmatic matter, I was interested in two questions:
* if everyone chose their colours at random, how many preferences are needed for there to be say at least a 95% chance that the process will work?
* how does this change as the preferences for a smaller number of countries get more heavily weighted?

This is a [bipartite matching problem](https://en.wikipedia.org/wiki/Matching_(graph_theory)), and graph theory would help solve it. In fact the `max_bipartite_match()` function in the `igraph` R package looks likely (I haven't tried myself) to do this directly if you ignore the order of preferences. Or the `solve_LSAP()` function in `clue` could use something called the Hungarian algorithm to solve it in a way that can give extra weight to people's higher preferences.

But for my learning purposes I wanted to ignore all that and think through how I'd solve this by myself. I approached this a couple of different ways&mdash;neither of them as good as the Hungarian algorithm sounds&mdash;and ran some simulations. 

It turns out that with 30 colours to choose from, four choices each is probably plenty. So to make the situation more interesting, in the simulations below I said we only had 15 colours to allocate to the 10 people. And I looked for solutions based on each person expressing 1, 2, 3, 4, or 5 preferred colours.

## Randomised greedy algorithm

The first method that occured to me was a randomised greedy algorithm with multiple restarts. This seemed pretty much how I would approach this if suddenly presented the problem in reality at a get-together with my in-laws. For this, I worked through the people's preferences one person at a time, giving them their most-preferred colour of those colours that are still available, knocking that colour out of the available list having done so. 

This means the first person is guaranteed their first choice; the second person is guaranteed at least their second choice; and so on.  If we reach a point where at least one person's preferred colours have all been taken up, I shuffle the order of the people and start again. The end result isn't guaranteed to find a solution even if one exists, because there could be some re-shuffling of people I don't try and in practice in the code below I only try 10 possible such shufflings. So this isn't optimal, but it's something that would give us an idea.

Here's the code that sets up the session and defines a function to run this particular simulation:

{% highlight R lineanchors %}
#---------------------set up-------------------
library(tidyverse)
library(furrr)
library(glue)

# parallel processing, five different worker sessions for each number of preferences we're going to try later
plan(multisession, workers = 5)

# number of colours to choose from:
colour_choices <- 15

#------------------randomised greedy algorithm-----------

# This was my first go at solving this problem by randomised greedy algorithm
# with multiple restarts.  I put the people in random order, give them the
# highest colour left. If this doesn't work, I try again with them in another
# random order, trying more random sequences of people depending on how many
# people there are before giving up.

# this approach tries to give people their highest available preference, while
# trying different orderings to minise failures:

run_sim <- function(
    people = LETTERS[1:10],
    colours = 1:colour_choices,
    prob = rep(1, length(colours)),
    num_preferences = 4,
    number_sequence_tries = length(people)
) {
    preferences <- expand_grid(person = people, pref = 1:num_preferences) |>
        group_by(person) |>
        mutate(
            colour = sample(
                colours,
                size = num_preferences,
                prob = prob,
                replace = FALSE
            )
        )

    best_result <- length(people)

    # we'll try a number of different random orderings of people to find a solution
    for (j in 1:number_sequence_tries) {
        if (best_result > 0) {
            # reset allocations of colours to people. Named vector of people's
            # allocated colours chosen for them (each element named after the
            # person)
            chosen <- set_names(rep(NA_integer_, length(people)), people)

            # sort the people in random order
            people_sequence <- sample(people, size = length(people))

            # Now we go through the people one at a time, giving them their highest
            # preference colour remaining:
            for (i in 1:length(people)) {
                remaining_colours <- colours[!colours %in% chosen]
                this_person <- people_sequence[i]
                their_prefs <- preferences |>
                    filter(person == this_person) |>
                    pull(colour)
                possible <- their_prefs[their_prefs %in% remaining_colours]
                if (length(possible) > 0) {
                    chosen[this_person] <- possible[1]
                } else {
                    chosen[this_person] <- NA
                }
            }
        }
        best_result <- min(sum(is.na(chosen)), best_result)
    }

    return(best_result)
}
{% endhighlight %}

The function returns the number of people who missed out on all their preferred colours. The results look like this:

```
> set.seed(124)
> run_sim(num_preferences = 1)
[1] 2
> run_sim(num_preferences = 4)
[1] 0
```
That is, for one run of the simulation where people are specified a single preferred colour each, two people missed out. On another run where people specified four preferred colours, no-one ran out.

## Allowing reallocation

At this point I asked Copilot for alternatives (still limited to roll-your-own options) and it came up with option, which allows reallocations between people and will find a solution so long as one exists, but does not give any weight to the actual sequence of each person's preferences (first, second, third, etc.):

{% highlight R lineanchors %}
#-----------better approach---------
#  the above method depends on the sequence that we try people, and shuffles
# them around to see if a sequence can be found that works. A better way is to
# potentially reallocate colours even after they have been allocated. Note:
# Copilot authored this function based on my example above (but I checked it and
# enhanced as the ambition of this experiment grew)

# This approach minimises failures, without taking into account the actual
# preferences. It might bive people their third or fourth course even if another
# solution would give more people their first choice.

run_reallocation_sim <- function(
    people = LETTERS[1:10],
    colours = 1:colour_choices,
    prob = rep(1, length(colours)),
    num_preferences = 4
) {
    preferences <- expand_grid(
        person = people,
        pref = 1:num_preferences
    ) |>
        group_by(person) |>
        mutate(
            colour = sample(
                colours,
                size = num_preferences,
                prob = prob,
                replace = FALSE
            )
        ) |>
        ungroup()

    # For each person, list their acceptable colours
    prefs <- split(preferences$colour, preferences$person)

    # Track which person has each colour
    allocated <- rep(NA_integer_, length(colours))

    # Try to allocate a colour to person i,
    # potentially reallocating other people
    match_person <- function(i) {
        for (colour in prefs[[i]]) {
            j <- match(colour, colours)

            if (visited[j]) {
                next
            }
            visited[j] <<- TRUE

            if (
                is.na(allocated[j]) ||
                    match_person(allocated[j])
            ) {
                allocated[j] <<- i
                return(TRUE)
            }
        }

        FALSE
    }

    # Try to match every person
    for (i in seq_along(people)) {
        visited <- rep(FALSE, length(colours))
        match_person(i)
    }

    # Minimum number of people without an acceptable colour
    length(people) - sum(!is.na(allocated))
}
{% endhighlight %}


## Experiment and results
So this is good enough for me, it's time to run an experiment.

Careful readers will have noted a `prob` parameter in the functions above which lets me specify unequal probabilities for people to choose colours. The idea here is to crudely model the idea that people will have similar tastes&mdash;presumably some of the colours are clearly more attractive than others and everyone will choose them. So in the simulations below I try three situations:
* Everyone chooses their preferred colours completely at random ("uniform preferences"):
* The first four colours are 4 or 5 times more likely to be chosen on an individual basis than the other eleven colours ("concentrated preferences")
* the first four colours are 10-20 times more likely to be chosen than the other eleven colours ("very concentrated preferences")

For each type of randomly generated preferences I run 1,000 simulations with each algorithm, for people stating 1, 2, 3, 4, or 5 preferred colours each. Because this is computationally intensive but uses very little memory, it's embarassingly parallel and I use the `furrr` package to do the work in 5 sessions at once. It's not optimised (the five sessions have different amounts of work) but it's good enough for today's purposes.

Here's the code that runs those simulations and presents the results

{% highlight R lineanchors %}
#----------------------run experiment-------------
# note a limitation with this is that each algorithm is being run on different
# sets of preferenes. A fairer test would be to generate the preferences outside
# the run_sim function and give it to both of them. But I'm not really that
# interested enough to do this.

# Case when everyone quite strongly prefers the top 4 colours:
unequal_probs <- c(5, 4, 4, 4, rep(1, colour_choices - 4))
very_unequal_probs <- c(20, 15, 10, 10, rep(1, colour_choices - 4))

# 5 different parallel sessions, one for each number of preferenes (p):
results <- future_map_dfr(
    1:5,
    function(p) {
        # 1,000 reps:
        map_dfr(1:1000, function(r) {
            tibble(
                pref = p,
                rep = r,

                # equal probabilities/preferences for all colours
                num_failed_m1 = run_sim(num_preferences = p),
                num_failed_m2 = run_reallocation_sim(num_preferences = p),

                # Unequal probabilities:
                num_failed_m1_ue = run_sim(
                    num_preferences = p,
                    prob = unequal_probs
                ),
                num_failed_m2_ue = run_reallocation_sim(
                    num_preferences = p,
                    prob = unequal_probs
                ),

                # Very unequal probabilities:
                num_failed_m1_vue = run_sim(
                    num_preferences = p,
                    prob = very_unequal_probs
                ),
                num_failed_m2_vue = run_reallocation_sim(
                    num_preferences = p,
                    prob = very_unequal_probs
                )
            )
        })
    },
    .options = furrr_options(seed = TRUE)
)

sum_results <- results |>
    group_by(pref) |>
    summarise(
        prop_failed_1 = mean(num_failed_m1 > 0),
        prop_failed_2 = mean(num_failed_m2 > 0),
        prop_failed_1_ue = mean(num_failed_m1_ue > 0),
        prop_failed_2_ue = mean(num_failed_m2_ue > 0),
        prop_failed_1_vue = mean(num_failed_m1_vue > 0),
        prop_failed_2_vue = mean(num_failed_m2_vue > 0),
    )

# shut down workers
plan(sequential)

sum_results |>
    gather(variable, value, -pref) |>
    mutate(
        algorithm = ifelse(
            grepl("_1", variable),
            "Randomised greedy",
            "With reallocation"
        ),
        probabilities = case_when(
            grepl("_ue$", variable) ~ "Concentrated preferences",
            grepl("_vue$", variable) ~ "Very concentrated preferences",
            TRUE ~ "Uniform preferences"
        )
    ) |>
    mutate(
        probabilities = fct_relevel(probabilities, "Uniform preferences")
    ) |>
    ggplot(aes(x = pref, y = value)) +
    facet_grid(algorithm ~ probabilities) +
    geom_col() +
    labs(
        x = "Number of preferred colours people are required to state",
        y = "Probability of someone missing out on all their preferred colours",
        title = "Bipartite matching simulation results - probability of failing to find a solution",
        subtitle = glue(
            "Allocating one colour out of {colour_choices} to each of 10 people, given a varying number of preferences allowed per person."
        )
    )
{% endhighlight %}

And here's the results!

<object type="image/svg+xml" data='/img/0337-bar-chart.svg' width='100%'><img src='/img/0337-bar-chart.png' width='100%'></object>

OK that was fun. Looks like if we think some of the target colours are going to be very popular, even five preferences isn't enough to guarantee a solution when 10 people are choosing from 15 colours. But when choosing from 30 colours (not shown), four is plenty.

Just as interesting is how much this changes as people's preferences for colours get more concentrated. If people are choosing colours simply at random, then three preferences is enough in the 10 person, 15 colours situation. But if they are all much more likely to choose the first four colours, even five preferences each isn't enough. 

For people who want the actual numbers behind the bars in the chart, here's a table. To interpret the column headings:
* `_ue` stands for unequal probabilities of people preferring the different colours, what is called "concentrated preferences" in the chart
* `_vue` stands for very unequal probabilities i.e. "Very concentrated preferences"
* `_1` and `_2` stand for the random start greedy algorithm and the reallocation bipartite matching algorithm respectively
* `pref` is the number of preferred colours people are required to state

| pref| prop_failed_1| prop_failed_2| prop_failed_1_ue| prop_failed_2_ue| prop_failed_1_vue| prop_failed_2_vue|
|----:|-------------:|-------------:|----------------:|----------------:|-----------------:|-----------------:|
|    1|         0.983|         0.974|            0.999|            0.994|             1.000|             1.000|
|    2|         0.343|         0.152|            0.744|            0.588|             0.985|             0.979|
|    3|         0.013|         0.000|            0.249|            0.079|             0.888|             0.759|
|    4|         0.000|         0.000|            0.050|            0.002|             0.563|             0.264|
|    5|         0.000|         0.000|            0.002|            0.000|             0.096|             0.005|

