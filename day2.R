
v <- paste0(rep("roygbv", 1000), collapse = "")
pattern <- aoc_input(2) |> stringr::str_split(pattern = "") |> unlist()

v_split <- stringr::str_split(v, pattern = "")

v_named <- setNames(unlist(v_split), 0:(length(v_split[[1]]) - 1))

# Part 2 -----------------------------------------------------------------

str_extract("r", pattern)
stringr::str_split("roygbv", pattern = "") |> unlist()

"rybryb"

s <- v_split[[1]][2:7]
first_letter <- lapply(pattern, \(x) match(x, s))

n <- setNames(pattern, first_letter)
n <- n[names(n) != "NA"]

pattern <- n[rev(order(names(n)))] |> unname()

# END --------------------------------------------------------------------

found_positions <- c(0)
lapply(pattern, \(x) {
# browser()
  max_pos <- max(found_positions)
  current_letters <- v_named[(max_pos + 2): (length(v_named) )]
  found_pos <- names(current_letters)[current_letters == x][[1]] |> as.integer()
  found_positions <<- c(found_positions, found_pos)
})

found_positions |> max()
