# ================================================================ #
#  AoC 2026 - Day 1                                                #
# ================================================================ #

# --- Files ------------------------------------------------
sample_dir <- file.path("sample")
data_dir <- file.path("data")

sample_file <- file.path(sample_dir, "2026_01")
data_file <- file.path(data_dir, "2026_01")
# --- Helpers ---------------------------------------------
# A simple inline so we can pipe to `[` without it looking weird
slice <- \(x, i) x[i]

# Read in sample
sample_data <- readLines(sample_file)
input_data <- readLines(data_file)

# --- Sample ------------------------------------------------
# By default it's character, which makes getting most common IDs easy with table
most_common <- table(sample_data) |>
    sort(decreasing = TRUE) |>
    names() |>
    slice(1:3)

# And multiply
sample_result <- prod(as.integer(most_common))

# Asserts
stopifnot(
    "Our logic is wrong!" = (
        all(c("76", "57", "43") %in% most_common) &
        sample_result == 186276
    )
)

# --- Part 1 ------------------------------------------------

# Let's just make a function to do all the above
multiply_most_common <- function(data, n = 3) {
    most_common <- table(data) |>
        sort(decreasing = TRUE) |>
        names() |>
        slice(seq_len(n))
    
    return(prod(as.integer(most_common)))
}

ans <- multiply_most_common(input_data)
# 206750750

# --- Part 2 -----------------------------------------------
# Pretty easy, we just sort the opposite direction
least_common <- table(sample_data) |>
    sort() |>
    names() |>
    slice(1:3)

sample_result_2 <- prod(as.integer(least_common))

stopifnot(
    "Our logic is wrong!" = (
        all(c("55", "78", "45") %in% least_common)
        && sample_result_2 == 193050
    )
)

multiply_least_common <- function(data, n = 3) {
    least_common <- table(data) |>
        sort() |>
        names() |>
        slice(seq_len(n))
    
    return(prod(as.integer(least_common)))
}

ans2 <- multiply_least_common(input_data)
# 25145320