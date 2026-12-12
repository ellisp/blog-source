library(tidyverse)
setwd(here::here("_working"))

# This was my first go at solving this problem by randomised greedy algorithm
# with multiple restarts.  I put the people in random order, give them the
# highest colour left. If this doesn't work, I try again with them in another
# random order, trying more random sequences of people depending on how many
# people there are before giving up.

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

    chosen <- set_names(rep(NA_integer_, length(people)), people)
    best_result <- length(chosen)

    # we'll try a number of different random orderings of people to find a solution
    for (j in 1:number_sequence_tries) {
        if (best_result > 0) {
            # reset allocations of colours to people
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


run_sim(num_preferences = 2)


#-----------better approach--------- the above method depends on the sequence
# that we try people, and shuffles them around to see if a sequence can be found
# that works. A better way is to potentially reallocate colours even after they
# have been allocated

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

results <- expand_grid(pref = 1:5, rep = 1:100) |>
    mutate(
        num_failed_m1 = NA,
        num_failed_m2 = NA,
        num_failed_m1_ue = NA,
        num_failed_m2_ue = NA
    )

for (i in 1:nrow(results)) {
    results[i, ]$num_failed_m1 <- run_sim(
        num_preferences = results[i, ]$pref
    )
    results[i, ]$num_failed_m2 <- run_reallocation_sim(
        num_preferences = results[i, ]$pref
    )
    results[i, ]$num_failed_m1_ue <- run_sim(
        num_preferences = results[i, ]$pref,
        prob = unequal_probs
    )
    results[i, ]$num_failed_m2_ue <- run_reallocation_sim(
        num_preferences = results[i, ]$pref,
        prob = unequal_probs
    )
}

results |>
    group_by(pref) |>
    summarise(
        prop_failed_1 = mean(num_failed_m1 > 0),
        prop_failed_2 = mean(num_failed_m2 > 0),
        prop_failed_1_ue = mean(num_failed_m1_ue > 0),
        prop_failed_2_ue = mean(num_failed_m2_ue > 0)
    )
