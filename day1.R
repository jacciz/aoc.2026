v <- aoc_input(1)

table(v) |> sort() |> names() |> tail(3) |> as.integer() |> prod()

table(v) |> sort() |> names() |> head(3) |> as.integer() |> prod()
