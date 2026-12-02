# ============================================================== #
# AoC 2026 - Day 2                                               #
# ============================================================== #

# --- Files ------------------------------------------------
data_dir <- file.path("data")
data_file <- file.path(data_dir, "2026_02")

# === Part 1 =======================================================

# There's some way to make this a looping sequence that I can't remember (modulo?)
# so I could just "cheat" and hardcode all the options, since there aren't that many

waypoint_matrix <- matrix(
    c(
        6, 1, 2, 3, 4, 5,
        5, 6, 1, 2, 3, 4,
        4, 5, 6, 1, 2, 3,
        3, 4, 5, 6, 1, 2,
        2, 3, 4, 5, 6, 1,
        1, 2, 3, 4, 5, 6
    ),
    nrow = 6,
    ncol = 6,
    byrow = TRUE,
    dimnames = list(
        c("r", "o", "y", "g", "b", "v"),
        c("r", "o", "y", "g", "b", "v")
    )
)

# --- Sample ----------------------------------------------------------
sample1 <- c("r", "o", "b", "b", "v", "b")
sample2 <- c("r", "r", "o", "y", "g", "b", "v")
sample3 <- c("r", "v", "b", "g", "y", "o", "r")
sample4 <- c("r", "v", "v", "v", "v", "v", "v")

total_moves <- function(x) {
    total <- 0
    for (i in seq_len(length(x) - 1)) {
        move <- waypoint_matrix[x[i], x[i + 1]]
        print(sprintf("Moving from %s -> %s (%d moves)", x[i], x[i + 1], move))
        total <- total + move
    }

    return(total)
}

# How's it look?
total_moves(sample1)

move <- \(x) sum(vapply(seq_len(length(x) - 1), \(i) waypoint_matrix[x[i], x[i + 1]], double(1)))

# Checking them all
stopifnot(
    move(sample1) == 16,
    move(sample2) == 11,
    move(sample3) == 30,
    move(sample4) == 35
)

part1 <- strsplit(scan(data_file, character()), "")[[1]]

ans1 <- move(c("r", part1))
# 3544

# === Part 2 ==============================================================================
# OK, now we have to sort things, it sounds like...

sorted_move <- function(prog) {
    total <- 0
    input <- prog
    current_pos <- "r"
    # Now we'll just "consume" the input
    while(length(input)) {
        # The optimal next step can be determined using the sort
        sorted_input <- waypoint_matrix[current_pos, ][input] |>
            sort(decreasing = TRUE)
        # R doesn't have a pop(), so we have to do this
        optimal_move <- names(sorted_input)[1]
        input <- names(sorted_input)[-1]
        
        print(
            sprintf(
                "Moving from %s -> %s (%d moves)",
                current_pos,
                optimal_move,
                waypoint_matrix[current_pos, optimal_move]
            )
        )
        total <- total + waypoint_matrix[current_pos, optimal_move]
        current_pos <- optimal_move
    }

    return(total)
}

# How's that look?
sample1_part2 <- c("r", "y", "b", "r", "y", "b")
sorted_move(sample1_part2)

sorted_move_final <- function(prog) {
    total <- 0
    current_pos <- "r"

    while(length(prog)) {
        # The optimal next step can be determined using the sort
        sorted_input <- waypoint_matrix[current_pos, ][prog] |>
            sort(decreasing = TRUE)

        # R doesn't have a pop(), so we have to do this
        optimal_move <- names(sorted_input)[1]
        prog <- names(sorted_input)[-1]
        
        total <- total + waypoint_matrix[current_pos, optimal_move]
        current_pos <- optimal_move
    }

    return(total)
}

sample2_part2 <- c("v", "r", "v", "b", "v", "g")
sample3_part2 <- c("g", "r", "o", "o", "v", "y", "y", "o", "y", "o")
sample4_part2 <- c(
    "r", "o", "y", "g", "b", "v", "r",
    "o", "y", "g", "b", "v", "r", "o",
    "y", "g", "b", "v"
)

# Check that we have the logic all right
stopifnot(
    sorted_move_final(sample1_part2) == 32,
    sorted_move_final(sample2_part2) == 33,
    sorted_move_final(sample3_part2) == 55,
    sorted_move_final(sample4_part2) == 103
)

ans2 <- sorted_move_final(part1)
# 5683