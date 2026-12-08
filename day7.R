aoc <- aoc_input(7)

# aoc <- c(
#   "A is at 10606,13707",
#   "B is +17,-161 from A",
#   "C is -91,+60 from D",
#   "E is at 10379,13888",
#   "G is +0,-0 from H",
#   "SHOVEL is between F and C",
#   "F is at 9960,13817",
#   "D is between E and B"
# )

# Functions --------------------------------------------------------------

remove_na_rows <- function(mat) {
  mat[rowSums(is.na(mat)) < ncol(mat), ]
}

letter_to_number <- function(letters){
  sapply(strsplit(letters, ""), \(chars)
  sum((match(chars, LETTERS)) * 26^rev(seq_along(chars) - 1))
)
}

fromCalcCoord <- function(row_to_match, all_coords) {
  known_value <- row_to_match[5]
  # 1st col is what we want to match
  match_row <- all_coords[all_coords[, 1] == known_value, , drop = FALSE]
  new_x <- (row_to_match[3]) + (match_row[2])
  new_y <- (row_to_match[4]) + (match_row[3])
  new_value <- row_to_match[2]
  # Returns a new row to put in all_coords
  if (is.na(new_x)) {
    return(all_coords)
  } else {
    new_row <- c(new_value, new_x, new_y)
    all_coords <- rbind(all_coords, new_row)
    all_coords
    # all_coords <- rbind(all_coords, new_row)
  }
}

betweenCalcCoord <- function(row_to_match, all_coords){

  between_from_row <- all_coords[all_coords[, 1] == row_to_match[3], , drop = FALSE]
  between_to_row <- all_coords[all_coords[, 1] == row_to_match[4], , drop = FALSE]

  if (length(between_from_row) == 0 || length(between_to_row) == 0) {
    return(all_coords)
  }
  diff_x <- (between_from_row[2]) - (between_to_row[2])

  diff_y <- (between_from_row[3]) - (between_to_row[3])
  new_row <- c(
    row_to_match[2],
    (between_to_row[2]) + (diff_x / 2),
    (between_to_row[3]) + (diff_y / 2)
  )
  all_coords <- rbind(all_coords, new_row)
  all_coords
}

# Fun Stuff --------------------------------------------------------------

all_coords <- stringr::str_match(aoc, "^([A-Z]+) is at ([0-9]+),([0-9]+)$") |>
  remove_na_rows()
all_coords <- all_coords[, 2:4]

all_coords[,1] <- letter_to_number(all_coords[,1])
all_coords <- apply(all_coords, 2, as.integer)

from <- stringr::str_match(
  aoc,
  "^([A-Z]+) is ([+-]?\\d+),([+-]?\\d+) from ([A-Z]+)$"
) |>
  remove_na_rows()

between <- stringr::str_match(
  aoc,
  "^([A-Z]+) is between ([A-Z]+) and ([A-Z+]+)"
) |>
  remove_na_rows()

from[,2] <- letter_to_number(from[,2])
from[,5] <- letter_to_number(from[,5])
from <- apply(from, 2, as.integer)
between[,2] <- letter_to_number(between[,2])
between[,3] <- letter_to_number(between[,3])
between[,4] <- letter_to_number(between[,4])
between <- apply(between, 2, as.integer)

# all_coords <- fromCalcCoord(from[1, ], all_coords)
# all_coords <- betweenCalcCoord(row_to_match = between[2, ], all_coords)

all_letters <- c(all_coords[,1], from[,2], from[,5], between[, 2:4]) |> unique()
known_coords <- all_coords[, 1] # 119? / 150
unknown_coords <- all_letters[!all_letters %in% known_coords]
nrow(all_coords)
# SHOVEL: 229680606

while(!24 %in% all_coords){

      for (letter_num in seq_along(all_letters)) {
     
          letter <- all_letters[letter_num]
        
        if(letter %in% all_coords[, 1]){
          next
        }        
          from_match <-  from[from[, 2] == letter, , drop = FALSE]
          between_match <-  between[between[, 2] == letter, , drop = FALSE]
        
        # Let's check if there's data!
          if(all(nrow(from_match) == 1)){
              all_coords <- fromCalcCoord(from_match, all_coords)
          }
        if(all(nrow(between_match) == 1)){      
            all_coords <- betweenCalcCoord(row_to_match = between_match, all_coords)
        }
      }    
}

nrow(all_coords)


letter_to_number("FDKC") %in% all_coords[,1] 

all_coords[all_coords[,1] == 24]

24 %in% all_letters
