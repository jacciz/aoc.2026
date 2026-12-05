aoc <- aoc_input(4)

make_reg_exp <- function(letters, wildcard = "x") {
  paste0(
    "(",
    strsplit(letters, "")[[1]],
    "|",
    wildcard,
    ")",
    collapse = ""
  )
}

merge_pattern <- function(a, b) {
  
  if(b == "Z" || a == "Z"){
    return("Z")
  }
  
  if (is.null(b) || length(b) == 0 || b == "") {
    return(a)
  }

  if (is.null(a) || length(a) == 0 || a == "") {
    return(b)
  }



  a <- strsplit(a, "")[[1]]
  b <- strsplit(b, "")[[1]]

  # b is the new, next string
  b_not_in_a <- b[!a %in% c("x", b)]
  if(any(b_not_in_a != "x")){
    return("Z")
  }

  out <- a
  out[a == "x"] <- b[a == "x"]

  paste0(out, collapse = "")
}

find_pattern <- function(s, section) {
  # section <- "oob"
  # browser()
  # print(section)
  # s <- stringr::str_replace_all(s, "\\?", "x")
  section <- stringr::str_replace_all(section, "\\?", "x")
  # print(section)
  s_length <- nchar(s)
  section_length <- nchar(section)

  i <- floor(s_length / section_length)
  remainder <- s_length %% section_length

  s_split <- substring(
    s,
    seq(1, nchar(s), by = section_length),
    pmin(seq(section_length, nchar(s), by = section_length), nchar(s))
  )

  s_split <- s_split[s_split != ""]

  section <- Reduce(merge_pattern, s_split) |> paste0(collapse = "")

  if(grepl("Z",section)){
    # browser()
    # s_split
    return(NULL)
  }

  find_this <- paste0("^", make_reg_exp(section))

  if_pattern_found_list <- lapply(
    seq_len(i),
    \(j) {
      stringr::str_detect(
        s_split[j],
        find_this
      )
    }
  )

  if_pattern_found <- all(unlist(if_pattern_found_list))

  if (all(remainder > 0 & if_pattern_found)) {
     s_end <- stringr::str_sub(s, -remainder)
    section_start <- substr(section, 1, remainder)
    find_this <- make_reg_exp(section_start)
    find_this <- gsub("\\(x\\|x\\)", replacement = "(r|o|y|g|b|v|x)", find_this)
    if_pattern_found <- stringr::str_detect(s_end, find_this)

    if (if_pattern_found) {
      return(section_length)
    }
    # return(if_pattern_found)
  }

  if (if_pattern_found & remainder == 0) {
    return(section_length)
  }
}

# 1) Iterate each part of a string
# 2) Each iteration, find i. Make a regex to search for first i.
#    But for the tail, see if that matches.
# 3) If matches -> good! Then find first iteration since it's the shortest

s <- "??bg?v??" # bvbg
all <- c()

s <- aoc |> paste0(collapse = "")
s <- stringr::str_replace_all(s, "\\?", "x")
# find_pattern(s, sec)
# 1403 is too low

# Just 1 iteration
for (i in seq_len(nchar(s))) {
  print(i)

  result <- find_pattern(s, substr(s, 1, i))

  if (!is.null(result)) {
    all <- c(all, result)
    break
  }
}

all <- c()
# A list of them for part 1
for (i in seq_len(length(aoc))) {
  for (j in seq_len(nchar(aoc[i]))) {
    #  print(aoc[i])
    s <- aoc[i]
    s <- stringr::str_replace_all(s, "\\?", "x")

    result <- find_pattern(s, substr(s, 1, j))

    if (!is.null(result)) {
      all <- c(all, result)
      break
    }
  }
}

all |> sum()

find_pattern(s, section = "oxxvx")
