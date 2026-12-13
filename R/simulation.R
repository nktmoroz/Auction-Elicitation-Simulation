rm(list = ls())
set.seed(3860)

iterations <- 1000
bidder_count <- 25

#generate one cohort of 25 bidders with drawn WTP and behavioral parameter value
generate_bidders <- function(n){
  data.frame(
    bidder_id = 1:n,
    w = round (rnorm(n, mean = 1000, sd = 50),2), #willingness to pay
    alpha = runif(n, 0.01, 0.10), #bid shading 
    gamma = rnorm(n, mean = 0.025, sd =0.01), #social sensitivity
    lambda = runif(n,0,0.5), #bidding aggressiveness
    theta = rnorm(n, mean = 0, sd = 0.025), #bidding anxiety
    eta =rnorm(n,mean = 0,sd = 5) #tremble
  )
}

#initialize behavior parameters based upon auction type. Zero out non-applicable parameters.
init_params <- function(bidders, auction_type){
  list(
    w = bidders$w,
    alpha = bidders$alpha * as.numeric(auction_type != "vickrey" & auction_type!= "english"),
    gamma = bidders$gamma * as.numeric(auction_type == "english"),
    lambda = bidders$lambda * as.numeric(auction_type == "english"),
    theta = bidders$theta *as.numeric(auction_type == "dutch"),
    eta = bidders$eta,
    is_english = as.numeric(auction_type == "english"),
    is_vickrey = as.numeric(auction_type == "vickrey"),
    is_dutch = as.numeric(auction_type == "dutch"),
    is_fpsb = as.numeric(auction_type == "fpsb")
  )
}

#run auction with current cohort of bidders
run_auction <- function(bidders,
                        batch_id,
                        auction_type){
  
  params <- init_params(bidders, auction_type)
  n<-nrow(bidders)
  
  w <- params$w
  alpha <- params$alpha
  gamma <-params$gamma 
  lambda <- params$lambda
  theta <- params$theta
  eta <- params$eta
  
  auction_open <- TRUE
  min_increment = 10
  period <- 0 # tracks the current auction period
  lead_bid <- if(auction_type == "dutch") 2000 else 100 #tracks the current highest bid
  lead_id <- 0 #tracks the current highest bidder
  rival_bid <- rep(0,n)
  wait_ticks <- rep(0, n)
  
  while(auction_open){
    period <- period + 1
    
    is_lead <- bidders$bidder_id == lead_id
    bid_max <- w * (1 + gamma * rival_bid) * (1 - alpha) + eta
    willing_list <- if(auction_type == "dutch"){
        wait_ticks <- wait_ticks + (w >= lead_bid)
      which(bid_max >= lead_bid * (1 - theta)^(wait_ticks^2))
    }else{
      which(!is_lead & (bid_max >= lead_bid + min_increment))
    }
    
    if(length(willing_list)>0){
      switch(auction_type,
             english = {
               lead <- if(length(willing_list) == 1) willing_list else sample(willing_list,1)
               lead_id <- bidders$bidder_id[lead]
               bid_jump <- round(max(min_increment, (bid_max[lead] - lead_bid) * lambda[lead]),2)
               lead_bid <- lead_bid + bid_jump
               rival_bid[-lead] <- rival_bid[-lead] +(bid_jump/w[-lead])
             },
             vickrey = {
               lead <- which.max(bid_max)
               lead_id <- bidders$bidder_id[lead]
               lead_bid <- bid_max[lead]
               auction_open <- FALSE
             },
             dutch ={
               lead <- if(length(willing_list) == 1) willing_list else sample(willing_list,1)
               lead_id <- bidders$bidder_id[lead]
               auction_open <- FALSE
             },
             fpsb = {
               lead <- which.max(bid_max)
               lead_id <- bidders$bidder_id[lead]
               lead_bid <- bid_max[lead]
               auction_open <- FALSE
             })
    }else{
      if(auction_type == "dutch" & auction_open){
        lead_bid <- lead_bid - min_increment
      }else{
      auction_open <- FALSE
      }
    }
  }

  winner <- bidders[bidders$bidder_id == lead_id,]
  
  return(data.frame(
    winner_id = lead_id,
    batch_id = batch_id,
    is_english = params$is_english,
    is_vickrey = params$is_vickrey,
    is_dutch = params$is_dutch,
    is_fpsb = params$is_fpsb,
    b_star = round(lead_bid, 2),
    w_star = round(winner$w, 2),
    alpha_star = alpha[lead],
    gamma_star  = gamma[lead],
    lambda_star = lambda[lead],
    theta_star = theta[lead],
    eta_star = eta[lead]
  ))
  
}

mechanisms   <- c("english", "vickrey", "dutch", "fpsb")
results_list <- vector("list", iterations)

for (i in 1:iterations) {
  bidders <- generate_bidders(bidder_count)
  
  #Run each mechanism on current set of bidders
  iter_results <- lapply(mechanisms, function(mech) {
    run_auction(bidders, batch_id = i, mech)
  })
  
  results_list[[i]] <- do.call(rbind, iter_results)
}

# Combine all iterations into one data set
all_results <- do.call(rbind, results_list)
rownames(all_results) <- NULL


saveRDS(all_results, file = "data/sim_results.rds")
