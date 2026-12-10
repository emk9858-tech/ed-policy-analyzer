######### Education Policy Impact Analyzer ##########################

# This policy_analyzer function is designed to analyze different policies 
# under different lens: overall, cost, effectiveness, and equity. 


################################################################################

###################

## DATASET ###############
policy_df <- data.frame(
  PolicyName = c(
    "Universal Pre-K",
    "Teacher Salary Increase",
    "Reading Intervention",
    "School Voucher Program"
  ),
  Cost = c(50, 30, 10, 25),
  StudentsAffected = c(50000, 40000, 15000, 10000),
  EquityScore = c(95, 80, 88, 45),
  EffectivenessScore = c(90, 75, 92, 60),
  PublicSupport = c(78, 71, 83, 52)
)
# The function titled "policy_analyzer" # 

policy_analyzer <- function(
    policy_df, evaluation_mode = "overall", print_plot = TRUE) 
{
  if(!is.data.frame(policy_df))
  {
    stop("policy_df must be a data frame.")
  }
  
  required_cols <- c(
    "PolicyName",
    "Cost",
    "StudentsAffected",
    "EquityScore",
    "EffectivenessScore",
    "PublicSupport"
  ) 
  
  if(!all(required_cols %in% colnames(policy_df))){     
      stop("Missing required columns.")
  }
  if(!is.numeric(policy_df$Cost)){
    stop("Cost must be numeric.")
  }
  
  if(!is.numeric(policy_df$StudentsAffected)){
    stop("StudentsAffected must be numeric.")
  }
  
  if(!is.numeric(policy_df$EquityScore)){
    stop("EquityScore must be numeric.")
  }
  
  if(!is.numeric(policy_df$EffectivenessScore)){
    stop("EffectivenessScore must be numeric.")
  }
  
  if(!is.numeric(policy_df$PublicSupport)){
    stop("PublicSupport must be numeric.")
  }
  if(!evaluation_mode %in%
     c("overall",
       "cost",
       "equity",
       "effectiveness")){
    stop("Invalid focus option.")
  }
  
  if(!is.logical(print_plot)){
    stop("print_plot must be TRUE or FALSE.")
  }
      
  if (evaluation_mode == "overall") {
    weights <- c(
      cost = .20,
      students = .20,
      equity = .20,
      effectiveness = .20,
      public = .20
    )
    
  } else if (evaluation_mode == "equity") {
    
    weights <- c(
      cost = .10,
      students = .15,
      equity = .45,
      effectiveness = .20,
      public = .10
    )
    
  } else if (evaluation_mode == "cost") {
    
    weights <- c(
      cost = .40,
      students = .25,
      equity = .10,
      effectiveness = .15,
      public = .10
    )
    
  } else {
    
    weights <- c(
      cost = .10,
      students = .15,
      equity = .15,
      effectiveness = .50,
      public = .10
    )
    
   } # enforce numeric format 
  policy_df$Cost_Scaled <- -as.numeric(scale(policy_df$Cost))
  policy_df$StudentsAffected_Scaled <- as.numeric(scale(policy_df$StudentsAffected))
  policy_df$EquityScore_Scaled <- as.numeric(scale(policy_df$EquityScore))
  policy_df$EffectivenessScore_Scaled <- as.numeric(scale(policy_df$EffectivenessScore))
  policy_df$PublicSupport_Scaled <- as.numeric(scale(policy_df$PublicSupport))
  
  # calculate the composite score
  score <- with(
    policy_df,
    Cost_Scaled * weights["cost"] +
      StudentsAffected_Scaled * weights["students"] +
      EquityScore_Scaled * weights["equity"] +
      EffectivenessScore_Scaled * weights["effectiveness"] +
      PublicSupport_Scaled * weights["public"]
  )
  
  # add scores to data frame
  policy_df$score <- round(score, 2)
  
  # rank policies
  rankings <- policy_df[order(policy_df$score,
                              decreasing = TRUE), ]
  
  # create a scatterplot
  if (print_plot) 
    {
    score_label <- switch(evaluation_mode,
                          "overall" = "Overall Policy Impact Score",
                          "cost" = "Cost Efficiency Score",
                          "equity" = "Equity Impact Score",
                         "effectiveness" = "Effectiveness Impact Score")
    plot(
      policy_df$Cost,
      policy_df$score,
      xlim = c(0, 65),
      ylim = c(-1.2, 1.2),
      main = paste("Cost vs", score_label),
      xlab = "Cost",
      ylab = score_label,
      pch = 19,
      col = "pink")
    
    abline(
      h = mean(policy_df$score),
      v = mean(policy_df$Cost),
      lty = 2,
      col = "gray50"
    )
    text(10, 1.1, "High Impact\nLow Cost", col = "darkgreen")
    
    text(50, 1.1, "High Impact\nHigh Cost", col = "darkorange")
    
    text(10, -1.1, "Low Impact\nLow Cost", col = "blue")
    
    text(50, -1.1, "Low Impact\nHigh Cost", col = "red")
    
    text(
      policy_df$Cost,
      policy_df$score,
      labels = paste(
        policy_df$PolicyName,
        "\nScore:",
        round(policy_df$score, 2)
      ),
      pos = 3,
      cex = 0.8
    )
  }
  # return objects
  return(list(
      rankings = rankings,
      scores = policy_df$score,
      weights = weights
    ))
}
  

## overall ## 

overall_results  <- policy_analyzer(
  policy_df,
  evaluation_mode = "overall"
)

overall_results$rankings

overall_results$scores

overall_results$weights



## Equity Focused ## 

equity_results <- policy_analyzer(
  policy_df,
  evaluation_mode = "equity"
)

equity_results$rankings
equity_results$weights
equity_results$scores

## Effectiveness Focused ## 


effectiveness_results <- policy_analyzer(
  policy_df,
  evaluation_mode = "effectiveness"
)


effectiveness_results$rankings
effectiveness_results$weights
effectiveness_results$scores

print(effectiveness_results$rankings) 

#Cost Focus ###
cost_results <- policy_analyzer(
  policy_df,
  evaluation_mode = "cost"
) 

cost_results$rankings
cost_results$weights 
cost_results$scores


  

