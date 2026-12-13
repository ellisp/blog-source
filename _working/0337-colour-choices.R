# Script tries a few different ways of allocating a fixed number (say 15) of
# colours to 10 people, one colour per person, having first asked the people to
# set preferences for which colours they would accept. One approach tries to
# give people thieer highest reamining allocation, suffling the order we go
# through people. This is not guaranteed to find a solution, but does give
# weight to the order of people's preferences. A second approach is guaranteed
# to find a combination of colours maximising preferences but doesn't necessarily maximise satisfaction.

#---------------------set up-------------------
library(tidyverse)
library(glue)
library(furrr)

# parallel processing, five different worker sessions for each number of preferences we're going to try later
plan(multisession, workers = 5)

setwd(here::here())
source(".Rprofile")
setwd(here::here("_working")) # specific to my blog-setup, delete in actual blog post


#------------------randomised greedy algorithm-----------

# This was my first go at solving this problem by randomised greedy algorithm
# with multiple restarts.  I put the people in random order, give them the
# highest colour left. If this doesn't work, I try again with them in another
# random order, trying more random sequences of people depending on how many
# people there are before giving up.

# this approach tries to give people their highest available prefernece, while
# trying different orderings to minise failures:
colour_choices <- 15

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

set.seed(124)
run_sim(num_preferences = 1)
run_sim(num_preferences = 4)


#-----------better approach---------
#  the above method depends on the sequence that we try people, and shuffles
# them around to see if a sequence can be found that works. A better way is to
# potentially reallocate colours even after they have been allocated. Note:
# Copilot authored this function based on my example above (but I checked it and
# enhanced as the ambition of this experiment grew)

# This approach minimiseds failures, without taking into account the actual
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

run_reallocation_sim(num_preferences = 1)
run_reallocation_sim(num_preferences = 2)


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

p <- sum_results |>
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

frs::svg_png(p, "../img/0337-bar-chart", w = 9, h = 6)

knitr::kable(sum_results) |> writeClipboard()
