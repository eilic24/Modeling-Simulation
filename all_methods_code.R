#-------------------------------------------------------------------------------
# Methods 1-3
#-------------------------------------------------------------------------------

#Packages
library(pbapply)
library(tidyverse)
#Sets random number
set.seed(1000)

#Constraints agreed on
n_row <- 12; n_col <- 6; n_pass <- n_row * n_col

#Random variables generated 
r_luggage <- function(n, p = 0.87) qbinom(runif(n), 1, p)
r_stow <- function(n, meanlog = log(2), sdlog = 0.6) ceiling(rlnorm(n, meanlog, sdlog))
r_elderly <- function(n, p = 0.10) qbinom(runif(n), 1, p)

#Plane base generating population of 5000 people
population <- data.frame(id = 1:5000, luggage = r_luggage(5000), elderly = r_elderly(5000))

#Take random sample and assign seats
plane_sample <- function(pop, n_pairs = 3) {
  pass <- pop[sample(nrow(pop), n_pass), ] #Randomly pick 72 people from the population
  seats <- expand.grid(row = 1:n_row, col = 1:n_col) #Lists all plane seats
  seats <- seats[sample(n_pass), ] #Shuffles all 72 seats
  #Give each passenger a seat
  pass$row <- seats$row
  pass$col <- seats$col
  #Families - 2 passengers in columns 1-2 of few random rows
  pass$family <- 0 #0 = not in a family
  for (r in sample(n_row, n_pairs)) { #n_pairs random rows
    pass$family[pass$row == r & pass$col %in% 1:2] <- r #Family id = the row number
  }
  pass
}

#Families board first, then elderly, then everyone else (by method constraint)
priority <- function(pass, key) {
  elderly <- pass$elderly == 1 #TRUE elderly
  family  <- pass$family > 0 #TRUE family
  key[elderly] <- -900 + runif(sum(elderly)) #Elderly ahead
  key[family]  <- -1000 + pass$family[family]   #Families first and stay together
  order(key) #Return passender index in boarding order
}

#Simulate one boarding
simulate_boarding <- function(pass, ord, seat_delay = 2, elderly_slow = 1.5) {
  n <- nrow(pass) #Number of passengers
  pos <- rep(0, n); rem <- rep(0, n) #pos is aisle row of each person, rem is ticks left stowing
  active <- rep(FALSE, n); seated <- rep(FALSE, n) #Active is in aisle, seated is done
  aisle <- rep(0, n_row) #Aisle cells, 0 = empty or pass index
  seat_occ <- matrix(FALSE, n_row, n_col) #Taken seats
  next_in <- 1; tick <- 0 #Next person in line and the clock
  
  #Extra time it takes when a passenger blocks the aisle at their row (stowing/wait for person sitting to move)
  service <- function(i) {
    r <- pass$row[i]; c0 <- pass$col[i]
    #Seats between them and aisle (left column 1-3, right 4-6)
    blockers <- if (c0 < 3) (c0 + 1):3 else if (c0 > 4) 4:(c0 - 1) else integer(0)
    stow <- if (pass$luggage[i] == 1) r_stow(1) else 0 #Stow time if bin
    if (pass$elderly[i] == 1) stow <- ceiling(stow * elderly_slow) #Elderly are slower
    n_block <- sum(seat_occ[r, blockers])
    shuffle <- if (n_block == 0) 0 else ceiling(sum(rgamma(n_block, shape = 3, rate = 3/5)))
    stow + shuffle #Delay for persons in the way
  }
  
  #Continue till all passengers are seated
  while (!all(seated)) {
    tick <- tick + 1 #One unit of time
    
    #Move people in line
    act <- which(active & !seated)
    act <- act[order(-pos[act])]
    for (i in act) {
      r <- pass$row[i] #Target row
      if (pos[i] == r) { #At their row
        if (rem[i] > 0) {
          rem[i] <- rem[i] - 1 #Stowing/In line
        } else {
          aisle[r] <- 0 #Done
          seated[i] <- TRUE #Seated
          seat_occ[r, pass$col[i]] <- TRUE #Seat taken
        }
      } else if (aisle[pos[i] + 1] == 0) { #The next aisle cell is free
        if (pos[i] > 0) aisle[pos[i]] <- 0 #Leave current aisle cell
        pos[i] <- pos[i] + 1 #Step forward row
        aisle[pos[i]] <- i #Occupy next cell
        if (pos[i] == r) rem[i] <- service(i) #Arrived at row and blocking time
      }
    }
    #Time to let the next person in, if first aisle cell is free
    if (next_in <= n && head(aisle, 1) == 0) {
      i <- ord[next_in] #Who is next in line
      active <- replace(active, i, TRUE) #Now in plane
      pos    <- replace(pos, i, 1) #At row 1
      aisle  <- replace(aisle, 1, i) #In aisle cell 1
      if (pass$row[i] == 1) rem <- replace(rem, i, service(i)) #Row 1 is their row
      next_in <- next_in + 1 #Move line
    }
  }
  tick #Total boarding time
}

#Run one simulation - boarding
run_sim <- function(order_fun) {
  pass <- plane_sample(population) #Fixed plane_sample
  simulate_boarding(pass, order_fun(pass)) #order_fun decices boarding order (method 1,2,3)
}

#Run simulation N times
run_sims <- function(N, order_fun, method_name, hist_breaks = 30) {
  set.seed(67) #Methods all start from same random place
  results_vec  <- pbreplicate(n = N, expr = {run_sim(order_fun)}) #N boarding times
  results_mean <- mean(results_vec) #Average boarding time
  results_sd   <- sd(results_vec) #Standard Deviation of boarding time
  results_dist <- hist(results_vec, breaks = hist_breaks, main = paste0("Boarding Times with Method ", method_name), xlab = "Boarding Time", ylab = "Frequency")
  list(times = results_vec, mean = results_mean, sd = results_sd, hist = results_dist) #Return as list
}

#Confidence Interval (95%) for Average Boarding Time
ci <- function(x) {
  m <- mean(x); se <- sd(x) / sqrt(length(x)) #Average and standard error
  c(mean = m, lower = m - 1.96 * se, upper = m + 1.96 * se)
}
n_sims <- 1000 #Number of simulated flights per method

#Method 1 - Completely Random
#Random boarding order, families/elederly still go first
order_random <- function(pass) priority(pass, runif(nrow(pass))) #Fixed, priority
method_1 <- run_sims(n_sims, order_random, "1 (Random)")
print(paste0("Method 1 Mean: ", round(method_1$mean, 2)))
print(paste0("Method 1 Standard Deviation: ", round(method_1$sd, 2)))
ci(method_1$times)

#Method 2 - Back to Front Boarding 
#Higher row numbers in back get lower keys, so they board first
#Random orders people within row
back_to_front <- function(pass)
  priority(pass, -pass$row + 0.5 * runif(nrow(pass)))
method_2 <- run_sims(n_sims, back_to_front, "2 (Back-to-Front)")
print(paste0("Method 2 Mean: ", round(method_2$mean, 2)))
print(paste0("Method 2 Standard Deviation: ", round(method_2$sd, 2)))
ci(method_2$times)

#Method 3 - Window, Middle, Aisle
#Groups = window seats (cols 1, 6), 2 = middle (cols 2, 5), 3 = aisle (cols 3, 4)
order_wma <- function(pass) {
  grp <- ifelse(pass$col %in% c(1, 6), 1, ifelse(pass$col %in% c(2, 5), 2, 3))
  priority(pass, grp + 0.5 * runif(nrow(pass))) #Random orderings of people within a group
}
method_3 <- run_sims(n_sims, order_wma, "3 (Window-Middle-Aisle)")
print(paste0("Method 3 Mean: ", round(method_3$mean, 2)))
print(paste0("Method 3 Standard Deviation: ", round(method_3$sd, 2)))
ci(method_3$times)

#Simulation Study - Class Recommendations
#Combine the three methods into one data frame for plotting
long <- data.frame(
  time = c(method_1$times, method_2$times, method_3$times),
  method = rep(c("1 Random", "2 Back-to-Front", "3 Window-Middle-Aisle"), each = n_sims)
)

#Figure 1: sanity check that the stow time generator looks right
hist(r_stow(10000), main = "Simulated stow times", xlab = "Stow time (ticks)")

#Figure 2: all three methods overlaid
ggplot(long, aes(x = time, fill = method)) +
  geom_histogram(aes(y = after_stat(density)), alpha = 0.5, position = "identity", bins = 30) +
  labs(x = "Boarding time (ticks)", y = "Density", fill = "Method")

#Figure 3: boxplot comparing methods
ggplot(long, aes(x = method, y = time)) + geom_boxplot() + labs(x = "Method", y = "Boarding time (ticks)")

#Figure 4: Q-Q plots, one per method (are the times roughly normal?)
par(mfrow = c(1, 3))
qqnorm(method_1$times, main = "Q-Q Method 1"); qqline(method_1$times)
qqnorm(method_2$times, main = "Q-Q Method 2"); qqline(method_2$times)
qqnorm(method_3$times, main = "Q-Q Method 3"); qqline(method_3$times)
par(mfrow = c(1, 1))

#-------------------------------------------------------------------------------
# Methods 4-6
#-------------------------------------------------------------------------------

#-------------------------------------------------------------------------------
# Boarding Sorting Functions and Passenger Shuffle Time Function
#-------------------------------------------------------------------------------
# Determine the order in which the passengers enter the plane for Methods 4-5
order_group <- function(full_df, group_num) {
  if (group_num == 1) {
    group_df <- subset(full_df, group == group_num)
    group_order_df <- group_df[order(group_df$in_family), ]
  } else {
    group_df <- subset(full_df, group == group_num)
    shuffled_idx <- sample(nrow(group_df))
    group_order_df <- data.frame(
      id = group_df$id[shuffled_idx], 
      target_seat = group_df$target_seat[shuffled_idx], 
      target_row = group_df$target_row[shuffled_idx], 
      overhead_time = group_df$overhead_time[shuffled_idx], 
      plane_mat_column = group_df$plane_mat_column[shuffled_idx], 
      elderly = group_df$elderly[shuffled_idx], 
      in_family = group_df$in_family[shuffled_idx]
    )
  }
  return(group_order_df)
}

# Passengers are sorted in reverse alphabetical order by seat type, then reverse numeric order by target row. This sorting is the Steffen method boarding order.
# Families and the elderly having priority boarding is ignored for this boarding method.
order_steffen <- function(df) {
  ordered_df <- df[order(-xtfrm(df$seat_type), -df$target_row), ]
  return(ordered_df)
}

# The gamma distribution is right-skewed and can model waiting times
passenger_shuffle_time <- function(n_block) {
  if (n_block == 0) {
    return(0)
  } else {
    return(ceiling(sum(rgamma(n = n_block, shape = 3, rate = 3/5))))   # mean = 5; sd = 2.9
  }
}

#-------------------------------------------------------------------------------
# Combined Prepare Function
#-------------------------------------------------------------------------------
prepare_func <- function(n_row, n_col, n_groups, pop_df, sim_type) {
  n_passengers <- n_row * n_col
  sample_df <- pop_df[sample(nrow(pop_df), n_passengers), ]
  sample_df$sample_id <- 1:n_passengers
  sample_df <- sample_df[, c("sample_id", setdiff(names(sample_df), "sample_id"))]
  sample_df$pop_id <- NULL
  
  # Each passenger has an assigned group and a seat that they will randomly choose.
  passengers <- data.frame(
    id = sample_df$sample_id, 
    target_seat = sample_df$sample_id, 
    target_row = c(rep(1:n_row, n_col)), 
    overhead = sample_df$overhead, 
    overhead_time = sample_df$overhead_time, 
    elderly = sample_df$elderly, 
    in_family = 0
  )
  
  # Shuffle where the passengers sit
  # Target seat and target row are fixed, who sits in each sit is shuffled
  shuffle_idx <- sample(nrow(passengers))
  cols_to_shuffle <- c("id", "overhead", "overhead_time", "elderly")
  passengers[cols_to_shuffle] <- passengers[shuffle_idx, cols_to_shuffle]
  
  # Each simulation has 3 families
  n_families <- 3
  
  # Find rows in columns 1-2 where an elderly person isn't assigned
  eligible_rows <- which(passengers$elderly[1:n_row] == 0 & passengers$elderly[(n_row + 1):(2 * n_row)] == 0)
  
  # Stop the run if there aren't enough eligible rows
  if (length(eligible_rows) < n_families) {
    stop(length(eligible_rows), " eligible rows for seating families together when ", n_families, " is needed.")
  } else {
    family_rows <- eligible_rows[sample.int(length(eligible_rows), n_families)] 
  }
  
  # Assign three families (each family is 2 people (1 adult and 1 child)) to eligible rows in columns 1 and 2 such that families sit next to each other
  passengers$in_family[family_rows] <- 1:n_families
  passengers$in_family[family_rows + n_row] <- 1:n_families
  
  # Grouping for Method 4
  if (sim_type == 4) {
    passengers <- passengers %>%
      mutate(
        group = case_when(
          in_family > 0 ~ 1,                       # Families board first
          elderly == 1 ~ 2,                        # Elderly passengers board second
          target_row == 1 | target_row == 2 ~ 3,   # First class
          target_row >= 3 & target_row <= 5 ~ 4,   # Business class
          TRUE ~ 5                                 # Economy
        )
      )
    
    # Grouping for Method 5  
  } else if (sim_type == 5) {
    passengers <- passengers %>%
      mutate(
        group = {
          g <- rep(0, n_passengers)
          g[g == 0 & in_family > 0] <- 1
          g[g == 0 & elderly == 1] <- 2
          remaining <- which(g == 0)
          g[remaining] <- sample(rep(3:n_groups, length.out = length(remaining)))
          g
        }
      )
    
    # Method 6 (Steffen) doesn't split the passengers into groups
  }
  
  # Relevant for all methods
  passengers <- passengers %>%
    mutate(
      plane_mat_column = case_when(
        target_seat >= 1 & target_seat <= (n_row) ~ 1,
        target_seat > (n_row) & target_seat <= (n_row * 2) ~ 2,
        target_seat > (n_row * 2) & target_seat <= (n_row * 3) ~ 3,
        target_seat > (n_row * 3) & target_seat <= (n_row * 4) ~ 4,
        target_seat > (n_row * 4) & target_seat <= (n_row * 5) ~ 5,
        target_seat > (n_row * 5) & target_seat <= (n_row * 6) ~ 6
      )
    )
  
  # Seat type only matters for Steffen
  if (sim_type == 6) {
    passengers <- passengers %>%
      mutate(
        seat_type = case_when(
          (plane_mat_column == 1 | plane_mat_column == 6) & target_row %% 2 == 1 ~ "window odd", 
          (plane_mat_column == 1 | plane_mat_column == 6) & target_row %% 2 == 0 ~ "window even", 
          (plane_mat_column == 2 | plane_mat_column == 5) & target_row %% 2 == 1 ~ "middle odd", 
          (plane_mat_column == 2 | plane_mat_column == 5) & target_row %% 2 == 0 ~ "middle even", 
          (plane_mat_column == 3 | plane_mat_column == 4) & target_row %% 2 == 1 ~ "aisle odd", 
          TRUE ~ "aisle even"
        )
      )
  }
  
  # Function output depends on boarding method
  if (sim_type == 4 | sim_type == 5) {   # Methods 4 and 5
    return(list(
      order_group(passengers, group_num = 1), 
      order_group(passengers, group_num = 2), 
      order_group(passengers, group_num = 3), 
      order_group(passengers, group_num = 4), 
      order_group(passengers, group_num = 5), 
      n_row, 
      n_col
    ))
    
  } else {   # Method 6 (Steffen)
    return(list((order_steffen(passengers)), n_row, n_col))
  }
}

#-------------------------------------------------------------------------------
# The Simulation Function
#-------------------------------------------------------------------------------
# Function for boarding a group
board_group <- function(group_order_df, plane_mat, time, n_row) {
  
  # Initializations
  next_person <- 1
  in_aisle <- rep(0, length.out = n_row)
  wait <- rep(-1, n_row)
  
  while (next_person <= nrow(group_order_df) || any(in_aisle > 0)) {
    time <- time + 1     # Increment the elapsed time
    
    for (i in which(in_aisle > 0)) {     # Loop through the rows of the plane, but only the ones in which there is a person in the aisle
      
      current_person_id <- in_aisle[i]                                                        # Get their id
      target_row <- group_order_df$target_row[group_order_df$id == current_person_id]         # Get their target row
      target_col <- group_order_df$plane_mat_column[group_order_df$id == current_person_id]   # Get the column of their target seat
      
      if (i == target_row) {   # If row i is that person's target row
        
        if (wait[i] < 0) {     # If that person just arrived at their target row for the first time
          overhead_time <- group_order_df$overhead_time[group_order_df$id == current_person_id]     # Get the time that they need at the overhead bin
          
          # Figure out how many people are between them and their seat
          if (target_col == 1) {                      # If they're in a left window seat
            n_block <- sum(plane_mat[i, 2:3] > 0)         # Find out if the left middle and left aisle seats are occupied
          } else if (target_col == 2) {               # If they're in a left middle seat
            n_block <- sum(plane_mat[i, 3] > 0)           # Find out if the left aisle seat is occupied
          } else if (target_col == 5) {               # If they're in a right middle seat
            n_block <- sum(plane_mat[i, 4] > 0)           # Find out if the right aisle seat is occupied
          } else if (target_col == 6) {               # If they're in a right window seat
            n_block <- sum(plane_mat[i, 4:5] > 0)         # Find out if the right middle and right aisle seats are occupied
          } else {                                    # They're in an aisle seat, and this issue doesn't apply to them
            n_block <- 0
          }
          
          shuffle_time <- passenger_shuffle_time(n_block)   # Get the time they'll spend getting around people who block their seat
          wait[i] <- overhead_time + shuffle_time           # Assign the total time units that they'll spend blocking the aisle
        }
        
        if (wait[i] == 0) {     # If that person is no longer blocking the aisle of their target row
          plane_mat[i, target_col] <- current_person_id     # Add that person to the plane matrix to indicate that they're fully seated
          in_aisle[i] <- 0   # Remove that person from the aisle
          wait[i] <- -1      # Reset the wait timer for this row because the person in this row is now fully seated
          
        } else {
          wait[i] <- wait[i] - 1     # If that person is not done in the aisle yet, decrease their wait timer by 1
        }
      }
    }
    
    # Loop through the back of the plane to the front, but skip the furthest back row (you can't advance if you're in the farthest back row)
    for (i in (n_row - 1):1) {
      
      # If the current aisle cell has a person in it
      # And if this cell does not have a person who is getting seated in their target row and blocking the aisle
      # And if the cell ahead does not have a person in it
      if (in_aisle[i] > 0 && wait[i] < 0 && in_aisle[i + 1] == 0) {
        in_aisle[i + 1] <- in_aisle[i]   # Move the current person ahead in the aisle by 1 row
        in_aisle[i] <- 0                 # Remove them from their current position
      }
    }
    
    # If there is still someone yet to enter the plane aisle and the aisle in the first row has a space
    if (next_person <= nrow(group_order_df) && in_aisle[1] == 0) {
      in_aisle[1] <- group_order_df$id[next_person]   # Assign that person to the first position of the aisle, letting them enter the plane
      next_person <- next_person + 1                  # Indicate that one more person has entered the plane
    }
  }
  return(list(plane_mat, time))
}

#-------------------------------------------------------------------------------
# Getting the Results (of one simulation)
#-------------------------------------------------------------------------------
run_one_sim <- function(sim_type, pop_df) {
  if (sim_type == 4 | sim_type == 5) {
    prepare_func_output <- prepare_func(n_row = 12, n_col = 6, n_groups = 5, pop_df = pop_df, sim_type = sim_type)
    group_1_order <- prepare_func_output[[1]]
    group_2_order <- prepare_func_output[[2]]
    group_3_order <- prepare_func_output[[3]]
    group_4_order <- prepare_func_output[[4]]
    group_5_order <- prepare_func_output[[5]]
    n_row <- prepare_func_output[[6]]
    n_col <- prepare_func_output[[7]]
    
    # Group 1 (Priority (Families))
    plane_mat_pre_group_1 <- matrix(0, nrow = n_row, ncol = n_col, byrow = TRUE)
    time_pre_group_1 <- 0
    
    board_group_1_results <- board_group(
      group_order_df = group_1_order, 
      plane_mat = plane_mat_pre_group_1, 
      time = time_pre_group_1, 
      n_row = n_row
    )
    
    # Group 2 (Priority (Elderly))
    plane_mat_pre_group_2 <- board_group_1_results[[1]]
    time_pre_group_2 <- board_group_1_results[[2]]
    
    board_group_2_results <- board_group(
      group_order_df = group_2_order, 
      plane_mat = plane_mat_pre_group_2, 
      time = time_pre_group_2, 
      n_row = n_row
    )
    
    # Group 3 (First Class/Group A)
    plane_mat_pre_group_3 <- board_group_2_results[[1]]
    time_pre_group_3 <- board_group_2_results[[2]]
    
    board_group_3_results <- board_group(
      group_order_df = group_3_order, 
      plane_mat = plane_mat_pre_group_3, 
      time = time_pre_group_3, 
      n_row = n_row
    )
    
    # Group 4 (Business Class/Group B)
    plane_mat_pre_group_4 <- board_group_3_results[[1]]
    time_pre_group_4 <- board_group_3_results[[2]]
    
    board_group_4_results <- board_group(
      group_order_df = group_4_order, 
      plane_mat = plane_mat_pre_group_4, 
      time = time_pre_group_4, 
      n_row = n_row
    )
    
    # Group 5 (Economy/Group C)
    plane_mat_pre_group_5 <- board_group_4_results[[1]]
    time_pre_group_5 <- board_group_4_results[[2]]
    
    board_group_5_results <- board_group(
      group_order_df = group_5_order, 
      plane_mat = plane_mat_pre_group_5, 
      time = time_pre_group_5, 
      n_row = n_row
    )
    
    # Final
    plane_mat_final <- board_group_5_results[[1]]
    time_final <- board_group_5_results[[2]]
    
  } else {
    prepare_func_output <- prepare_func(n_row = 12, n_col = 6, n_groups = 1, pop_df = pop_df, sim_type = sim_type)
    passengers_sorted <- prepare_func_output[[1]]
    n_row <- prepare_func_output[[2]]
    n_col <- prepare_func_output[[3]]
    
    plane_mat_before <- matrix(0, nrow = n_row, ncol = n_col, byrow = TRUE)
    time_before <- 0
    
    board_steffen <- board_group(
      group_order_df = passengers_sorted, 
      plane_mat = plane_mat_before, 
      time = time_before, 
      n_row = n_row)
    
    plane_mat_final <- board_steffen[[1]]
    time_final <- board_steffen[[2]]
  }
  return(time_final)
}

#-------------------------------------------------------------------------------
#  Running the simulation with each method
#-------------------------------------------------------------------------------
run_many_sims <- function(N, sim_type, pop_df) {
  results_vec <- pbreplicate(n = N, expr = {run_one_sim(sim_type = sim_type, pop_df = pop_df)})
  results_mean <- mean(results_vec)
  results_sd <- sd(results_vec)
  return(list(results_vec, results_mean, results_sd))
}

# Generate a population of 5000 people
set.seed(67)
pop_df <- data.frame(
  pop_id = 1:5000, 
  overhead = rbinom(5000, 1, 0.87), 
  elderly = rbinom(5000, 1, 0.1)
)

# Model the time that a passengers takes to stow their luggage in the overhead bin using the log-normal distribution
# Log-normal distribution is right-skewed
# curve(dlnorm(x, log(2), 0.6), from = 0, to = 10)
pop_df$overhead_time <- ifelse(pop_df$overhead == 1, ceiling(rlnorm(n = 5000, meanlog = log(2), sdlog = 0.6)), 0)

n_sims <- 1000
hist_breaks <- 30
num_dec <- 2

# Method 4 Results (Tiered Boarding)
method_4_results <- run_many_sims(N = n_sims, sim_type = 4, pop_df = pop_df)
hist(method_4_results[[1]], breaks = hist_breaks, main = "Boarding Times with Method 4 (Tiered Boarding)", xlab = "Boarding Time", ylab = "Frequency")
print(paste0("Method 4 Mean: ", round(method_4_results[[2]], num_dec)))
print(paste0("Method 4 Standard Deviation: ", round(method_4_results[[3]], num_dec)))
ci(method_4_results[[1]])

# Method 5 Results (Open Seating, Passengers Enter in Waves)
method_5_results <- run_many_sims(N = n_sims, sim_type = 5, pop_df = pop_df)
hist(method_5_results[[1]], breaks = hist_breaks, main = "Method 5 (Open Seating, Passengers Enter in Waves)", xlab = "Boarding Time", ylab = "Frequency")
print(paste0("Method 5 Mean: ", round(method_5_results[[2]], num_dec)))
print(paste0("Method 5 Standard Deviation: ", round(method_5_results[[3]], num_dec)))
ci(method_5_results[[1]])

# Method 6 Results (Steffen Method)
method_6_results <- run_many_sims(N = n_sims, sim_type = 6, pop_df = pop_df)
hist(method_6_results[[1]], breaks = hist_breaks, main = "Method 6 (Steffen Method)", xlab = "Boarding Time", ylab = "Frequency")
print(paste0("Method 6 Mean: ", round(method_6_results[[2]], num_dec)))
print(paste0("Method 6 Standard Deviation: ", round(method_6_results[[3]], num_dec)))
ci(method_6_results[[1]])

# Combine all results
all_results <- data.frame(
  time = c(method_4_results[[1]], method_5_results[[1]], method_6_results[[1]]),
  method = rep(c("4 Tiered Boarding", "5 Open Seating, Passengers Enter in Waves", "6 Steffen Method"), each = n_sims)
)

results_table <- data.frame(
  method = c("Tiered Boarding (Method 4)", "Open Seating, Passengers Enter in Waves (Method 5)", "Steffen Method (Method 6)"),
  mean = c(round(method_4_results[[2]], num_dec), round(method_5_results[[2]], num_dec), round(method_6_results[[2]], num_dec)),
  sd = c(round(method_4_results[[3]], num_dec), round(method_5_results[[3]], num_dec), round(method_6_results[[3]], num_dec))
)

# Plot of all three methods overlaid
ggplot(all_results, aes(x = time, fill = method)) +
  geom_histogram(aes(y = after_stat(density)), alpha = 0.5, position = "identity", bins = 30) +
  labs(x = "Boarding Time (Ticks)", y = "Density", fill = "Method")

# Boxplots of boarding times
ggplot(all_results, aes(x = method, y = time)) +
  geom_boxplot() +
  labs(x = "Method", y = "Boarding time (Ticks)")

# Check normality of all three methods
par(mfrow = c(1, 3))
qqnorm(method_4_results[[1]], main = "Q-Q Method 4"); qqline(method_4_results[[1]])
qqnorm(method_5_results[[1]], main = "Q-Q Method 5"); qqline(method_5_results[[1]])
qqnorm(method_6_results[[1]], main = "Q-Q Method 6"); qqline(method_6_results[[1]])
par(mfrow = c(1, 1))

# # Running the Steffen method with more simulations to check its normality
# n_sims <- 10000
# method_6_results <- run_many_sims(N = n_sims, sim_type = 6, pop_df = pop_df)
# hist(method_6_results[[1]], breaks = hist_breaks, main = "Method 6 (Steffen Method)", xlab = "Boarding Time", ylab = "Frequency")
# par(mfrow = c(1, 3))
# qqnorm(method_6_results[[1]], main = "Q-Q Method 6"); qqline(method_6_results[[1]])
# par(mfrow = c(1, 1))

#-------------------------------------------------------------------------------
# All Methods Overlaid
#-------------------------------------------------------------------------------
long <- data.frame(time = c(method_1$times, method_2$times, method_3$times, method_4_results[[1]], method_5_results[[1]], method_6_results[[1]]), 
                   method = rep(c("1 Random", "2 Back-to-Front", "3 Window-Middle-Aisle", "4 Class Groups", "5 Random Groups", "6 Steffen"), each = n_sims))

long$method <- factor(long$method, levels = unique(long$method))

# Figure 2: all six methods overlaid (frequency)
ggplot(long, aes(x = time, fill = method)) +
  geom_histogram(alpha = 0.4, position = "identity", bins = 30) +
  labs(x = "Boarding time (ticks)", y = "Frequency", fill = "Method")