aoc <- aoc_input(5)

aoc <- "[9] [*9] [/2] [1->9] [oct] [bksp]"
aoc <- strsplit(aoc, "\\[|\\]")[[1]] |> trimws()
aoc <- aoc[aoc != ""]
aoc

# just to add keys
# aoc <- setNames(aoc, 1:length(aoc))
# A - appends value
# *A -  multiplies by A
# /A divided by A, rounded down
# A->B Replaces all instanced of A with B
# oct - as.octmode(123)
# bksp - removes right-most position. 0 if it cannot

# bksp + bksp = 0
n_aoc <- length(aoc)
idx <- expand.grid(1:n_aoc, 1:n_aoc, 1:n_aoc)

idx
# idx <- expand.grid(1:6, 1:6)

# idx <- expand.grid(1:6)

perform_task <- function(button, original_value){
  print(button)
  print(original_value)
  
# browser()
  button_int <- as.integer(gsub("\\D", "", button)) |> suppressWarnings()


  if(grepl("^\\*", button)){
    return(prod(original_value, button_int))
  }

  if(grepl("^\\/", button)){
    return(floor(original_value / button_int))
  }

  if(grepl("->", button)){
    split <- strsplit("23->1", "->")[[1]]  
    return(gsub(split[1], replacement = split[2], original_value))
  }

  if(grepl("oct", button)){
   return(as.integer(as.character(as.octmode(original_value))))
  }

  if(grepl("bksp", button)){
    if(nchar(as.character(original_value)) == 1){
      return(0L)
    }
    new_value <- stringr::str_sub(original_value, 1, nchar(original_value) - 1)
    return(as.integer(new_value))
  }

  # put it last bc other !is.na(button) can trigger from other button types
  if(!is.na(button)){
    if(original_value == 0){
      return(as.integer(button))
    } else {
      return(paste0(original_value, button, collapse = "") |> as.integer())
    }
}
  "NEVER"
}

current_value <- 0
current_row <- idx[3,]

current_row = data.frame(1, 1, 1)

for(row in idx){
  current_row <- idx[row,]
}
# for each column in current_row
for(col_i in seq_along(1:ncol(current_row))){
  button_id <- current_row[,col_i] |> unname()
  button <- aoc[button_id] |> unname()
  print(button)
  current_value <- perform_task(button, original_value = current_value)  
}

current_value


# Caveats
# counting each distinct number only once
