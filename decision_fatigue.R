getwd()
setwd("/Users/rohitjaiswal/Documents/R")
data = read.csv("human_decision_fatigue_dataset.csv")
data
summmary(data)
head(data)
nrow(data)
ncol(data)

#Let's run regression

core_regression=lm(Decision_Fatigue_Score ~ Hours_Awake + Decisions_Made +
     Task_Switches + Sleep_Hours_Last_Night +
     Stress_Level_1_10 + Cognitive_Load_Score, data)


# The results reveal that Hours awake, sleeps hours last night and cognitive load are the major predictors of decision fatigue scores, with values 3.29, -4.31 and 2.89 respectively.
# This demonstrates that for every hour awake decision fatigue increases by 3.3 units.
# For every extra hour of sleep, decision fatigue decreases by 4.311 units.
# Higher cognitive load increases decision fatigue


colnames(data)

core_regression

lm(Decision_Fatigue_Score ~ poly(Decisions_Made, 2), data)

model_raw <- lm(
  Decision_Fatigue_Score ~ Decisions_Made + I(Decisions_Made^2),
  data = data
)

summary(model_raw)

#Let's visualise the model

plot(data$Decisions_Made, data$Decision_Fatigue_Score)
curve(
  predict(model_raw,
          newdata = data.frame(
            Decisions_Made = x)),
  add = TRUE
)


lm(Error_Rate ~ Avg_Decision_Time_sec + Decision_Fatigue_Score, data)

model_std <- lm(
  scale(Error_Rate) ~ scale(Avg_Decision_Time_sec) +
    scale(Decision_Fatigue_Score),
  data = data
)

summary(model_std)

#Conclusion
#A 1 SD increase in decision time is associated with a 0.027 SD decrease in error rate, controlling for fatigue.
# A 1 SD increase in decision fatigue is associated with a 0.80 SD increase in error rate, even after controlling for decision time.
# Decision fatigue was the dominant predictor of decision errors, far outweighing the contribution of decision speed, indicating that performance breakdown under fatigue reflects impaired cognitive control rather than speed–accuracy tradeoffs.
