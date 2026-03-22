mutate(State1_Prob = ifelse(State1_Prob == 0, .Machine$double.eps,
                            ifelse(State1_Prob == 1, 1 - .Machine$double.eps, State1_Prob)),
       State2_Prob = ifelse(State2_Prob == 0, .Machine$double.eps,
                            ifelse(State2_Prob == 1, 1 - .Machine$double.eps, State2_Prob))) %>% 
  mutate(asin_state1_Prob =  log(State1_Prob / (1 - State1_Prob)), asin_state2_Prob = log(State2_Prob / (1 - State2_Prob)) )




