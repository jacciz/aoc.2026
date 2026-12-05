aoc_input <- function(day, year = 2026) {
  url <- sprintf("https://adventofcode.com/%d/day/%d/input", year, day)
  con <- url(
    url,
    headers = c(Cookie = paste0("session=", Sys.getenv("AOC_SESSION")))
  )
  lines <- readLines(con)
  close(con)
  return(lines)

  # v <- strsplit(trimws(txt), "\n")[[1]]
  # httr2::request(sprintf("https://adventofcode.com/%d/day/%d/input", year, day)) |>
  #   httr2::req_headers(
  #     Cookie = paste0("session=", Sys.getenv("AOC_SESSION")),
  #     `User-Agent` = "github.com/yourname/aoc2026 by you@example.com"
  #   ) |>
  #   httr2::req_perform() |>
  #   httr2::resp_body_string()
}
