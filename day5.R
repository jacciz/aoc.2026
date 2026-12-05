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
# idx1 <- expand.grid(1:n_aoc, 1:n_aoc, 1:n_aoc)
# idx2 <- expand.grid(1:n_aoc, 1:n_aoc)
# idx3 <- expand.grid(1:n_aoc)
# idx <- Reduce(dplyr::bind_rows, list(idx1, idx2, idx3))

# For all possible combos
idx <- lapply(seq_len(n_aoc), \(k) {
  do.call(
    expand.grid,
    rep(list(seq_len(n_aoc)), k)
  )
}) |> data.table::rbindlist(fill = TRUE) |> as.matrix()


perform_task <- function(button, original_value){
  
  button_int <- as.integer(gsub("\\D", "", button)) |> suppressWarnings()

  if(grepl("^\\*", button)){
    v <- prod(original_value, button_int)
    if(v > 9999){
      return(original_value)
    } else {
      return(v)
    }
  }

  if(grepl("^\\/", button)){
    return(floor(original_value / button_int))
  }

  if(grepl("->", button)){
    split <- strsplit(button, "->")[[1]]
    return(gsub(split[1], replacement = split[2], original_value) |> as.integer())
  }

  if(grepl("oct", button)){
    v <- as.integer(as.character(as.octmode(original_value)))
    if(v > 9999){
      return(original_value)
    } else {
      return(v)
    }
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
    } else if(nchar(original_value) >= 4){
      return(original_value)
    } else{
      # Trying  |> as.numeric() because this number is larger than integer allows for
      return(paste0(original_value, as.integer(button), collapse = "")  |> as.integer())
    }
  }
  return("NEVER")
}

# bksp_positions <- 6

aoc_map <- setNames(aoc, 1:n_aoc)

matched <- idx %in% names(aoc_map)
idx[matched] <- aoc_map[idx[matched]]


current_value <- 0
all_values <- c()

for(row in seq_len(nrow(idx))){

  # Adding drop = FALSE to keep it a matrix
  current_row <- idx[row , , drop = FALSE]
  # print(current_row)
  current_value <- 0
for (col_i in seq_len(ncol(current_row))) {

  button <- unname(current_row[ , col_i])
# print(button_id)
  if(is.na(button)
     ) {
      current_value <- current_value
      next
     }
  
# if (row == 10) browser()
  current_value <- perform_task(
    button,
    original_value = current_value
  )

}
  # Let's not even store this
  if(current_value %in% all_values){
    next
  }
 all_values <- c(all_values, current_value)
}

# 1530240
all_values  |> unique() |> sum()

# 841884 is too low


# One Row ----------------------------------------------------------------
aoc
# for each column in current_row
current_row <- idx[10,]

current_row = data.frame( "9",  "*9", "1->9" )
current_value <- 0
for(col_i in seq_len(ncol(current_row))){
  button <- unname(current_row[ , col_i])
  # print(button)
  # browser()
  current_value <- perform_task(button, original_value = current_value)

    if(current_value > 9999){
    current_value <- prev_value
    next
  }
}
current_value


# Caveats
# counting each distinct number only once
