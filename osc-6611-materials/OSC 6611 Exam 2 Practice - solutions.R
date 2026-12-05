# OSC 6611 Practice Exam 2: solutions
# B. Kadiyala, Fall 2026

if (!require("queueing")) install.packages("queueing")
library(queueing)

# ----------------------------------------------------------------------------
# Questions 1-5: Receiving bay at a distribution center
# 4 vans per hour; 10 minutes per van, so mu = 60/10 = 6 per hour; one operator.
# Rates are per HOUR, so every time R reports is in hours.
# ----------------------------------------------------------------------------
dock_input  <- NewInput.MMC(lambda = 4, mu = 6, c = 1, n = 10)
dock_output <- QueueingModel(dock_input)
Report(dock_output)

# Q1: fraction of time the operator is busy = utilization
dock_output$RO                    # 0.667 (= 4/6)

# Q2: average wait BEFORE unloading begins = time in line, Wq, in minutes
dock_output$Wq                    # 0.333 hours
dock_output$Wq * 60               # 20 minutes

# Q3: vans waiting plus the van being unloaded = number in SYSTEM, L
dock_output$L                     # 2.00 vans
4 * dock_output$W                 # Little's law check: L = lambda * W

# Q4: with two operators (M/M/2), total time at the bay in minutes
dock_input_2  <- NewInput.MMC(lambda = 4, mu = 6, c = 2, n = 10)
dock_output_2 <- QueueingModel(dock_input_2)
dock_output_2$W                   # 0.1875 hours
dock_output_2$W * 60              # 11.25 minutes: 10 unloading + 1.25 in line
dock_output_2$Wq * 60             # 1.25 minutes in line

# Q5: reduction in van waiting cost from the second operator (wages not counted)
# Only vans in LINE incur the $120/hour waiting cost, so waiting cost = Lq * 120.
wait_cost <- 120
dock_output$Lq * wait_cost                            # $160.00 per hour with one operator
dock_output_2$Lq * wait_cost                          # $10.00 per hour with two operators
dock_output$Lq * wait_cost - dock_output_2$Lq * wait_cost   # $150.00 reduction per hour

# ----------------------------------------------------------------------------
# Question 6: Little's law at the bookstore checkout (mixed units)
# lambda = 90 per hour, Wq = 4 minutes. Put both in the same unit first.
# ----------------------------------------------------------------------------
90 / 60                           # 1.5 students per minute
90 / 60 * 4                       # Lq = lambda * Wq = 6 students in line
90 * (4 / 60)                     # same thing in hours: 6
# No queueing model is needed: Little's law holds for any stable system.

# ----------------------------------------------------------------------------
# Questions 7-13: Ticket windows at Powder Peak
# 2.4 skiers per minute; 50 seconds per skier, so mu = 60/50 = 1.2 per minute;
# three windows, one line. Rates are per MINUTE, so R's times are in minutes.
# Pn[1] is P(0) because R indexes from 1.
# ----------------------------------------------------------------------------
ski_input  <- NewInput.MMC(lambda = 2.4, mu = 60/50, c = 3, n = 10)
ski_output <- QueueingModel(ski_input)
Report(ski_output)
round(ski_output$Pn, 4)           # P(0), P(1), P(2), P(3), P(4), ...

# Q7: served immediately = fewer than 3 in the system = P(0) + P(1) + P(2)
sum(ski_output$Pn[1:3])           # 0.556

# Q8: exactly one skier in LINE = 3 being served + 1 waiting = 4 in the system = P(4)
ski_output$Pn[5]                  # 0.099

# Q9: exactly one agent idle = exactly two busy = 2 in the system = P(2)
ski_output$Pn[3]                  # 0.222

# Q10: average wait in line, in seconds
ski_output$Wq                     # 0.370 minutes
ski_output$Wq * 60                # 22.2 seconds
ski_output$Lq / 2.4               # Little's law check: Wq = Lq / lambda = 0.370 minutes

# Q11: total hourly cost. Waiting cost is $2.50 per skier-MINUTE: convert to per hour.
wage      <- 15
wait_cost <- 2.50 * 60            # $150 per skier-hour in line
ski_output$Lq                     # 0.889 skiers in line on average
wait_cost * ski_output$Lq + wage * 3                                           # $178.33

# Q12: smallest number of windows with average wait in line <= 10 seconds.
# Set up a new model for each staffing level and convert Wq to seconds.
ski_output$Wq * 60                                                             # 22.2 s with 3 windows: too long

ski_output_4 <- QueueingModel(NewInput.MMC(lambda = 2.4, mu = 60/50, c = 4, n = 10))
ski_output_4$Wq * 60                                                           # 4.3 s with 4 windows  <- meets the target

ski_output_5 <- QueueingModel(NewInput.MMC(lambda = 2.4, mu = 60/50, c = 5, n = 10))
ski_output_5$Wq * 60                                                           # 1.0 s with 5 windows (more than needed)
# Answer: 4 windows

# Q13: change in total hourly cost when the 4th window opens
ski_output_4$Lq                                                                # 0.174 skiers in line
(ski_output$Lq - ski_output_4$Lq) * wait_cost                                  # $107.25 of waiting cost removed
(wait_cost * ski_output_4$Lq + wage * 4) - (wait_cost * ski_output$Lq + wage * 3)   # -92.25
# One more wage (+$15) but $107.25 less waiting cost: total cost FALLS by $92.25,
# from $178.33 to $86.09 per hour.
