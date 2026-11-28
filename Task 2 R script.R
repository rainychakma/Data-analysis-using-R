#Opening the csv file.
data = read.csv(file.choose())
View(data)


#Convert measurement columns to numeric values.
data$Age= as.numeric(data$Age)
data$Monthly_Income= as.numeric(data$Monthly_Income)
data$AI_Usage_Hours_Per_Day =  as.numeric(data$AI_Usage_Hours_Per_Day)
data$Monthly_AI_Cost = as.numeric(data$Monthly_AI_Cost)
data$Productivity_Score = as.numeric(data$Productivity_Score)
data$Accuracy_Rating = as.numeric(data$Accuracy_Rating)
data$Satisfaction_Score = as.numeric(data$Satisfaction_Score)
data$Time_Saved_Hours_Per_Week = as.numeric(data$Time_Saved_Hours_Per_Week)
data$Work_or_Study_Hours_Per_Day = as.numeric(data$Work_or_Study_Hours_Per_Day)



#1. How are respondents distributed by age?
library(ggplot2)
ggplot(data, aes(x = Age)) +
  geom_histogram(binwidth = 5, boundary = 0,
                 fill = "steelblue", color = "white") +
  labs(
    title = "Respondents by Age",
    x = "Age (years)",
    y = "Number of respondents"
  ) +
  theme_minimal() + 
  coord_cartesian(xlim = c(15, 60)) 
  #To make a zoomed histogram that focuses on the main age range

ggplot(data, aes(y = Age)) +
  geom_boxplot(fill = "lightblue") +
  labs(
    title = "Age Spread and Outliers",
    y = "Age (years)"
  ) +
  theme_minimal()



#2. What is the gender distribution?
gender_counts = as.data.frame(table(data$Gender))
names(gender_counts) = c("Gender", "n")

ggplot(gender_counts, aes(x = reorder(Gender, -n), y = n)) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Respondents by Gender",
    x = "Gender",
    y = "Number of respondents"
  ) +
  theme_minimal()



#3. How many respondents are students versus professionals?
User_Type_counts = as.data.frame(table(data$User_Type))
names(User_Type_counts) = c("User_Type", "n")

ggplot(User_Type_counts, aes(x = User_Type , y = n)) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Respondents by User Type",
    x = "Users",
    y = "Number of respondents"
  ) +
  theme_minimal()



#4. What education levels are represented?
education_counts = as.data.frame(table(data$Education_Level))
names(education_counts) = c("Education_Level", "n")

ggplot(education_counts,
       aes(x = reorder(Education_Level, n), y = n)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Respondents by Education Level",
    x = "Education level",
    y = "Number of respondents"
  ) +
  theme_minimal()



#5. Which countries have the most respondents?
country_counts = as.data.frame(table(data$Country))
names(country_counts) = c("Country", "n")

ggplot(country_counts,
       aes(x = reorder(Country, n), y = n)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Respondents by Country",
    x = "Country",
    y = "Number of respondents"
  ) +
  theme_minimal()



#6. How do demographics differ between students and professionals?
#Age by user type: side-by-side boxplots
boxplot(
  Age ~ User_Type,
  data = data,
  col = c("steelblue", "orange"),
  main = "Age by User Type",
  xlab = "User type",
  ylab = "Age (years)"
)

#Gender by user type: 100% stacked bars
gender_table = table(data$User_Type,data$Gender)
gender_percent = prop.table(gender_table, margin = 1) * 100

barplot(
  t(gender_percent),
  beside = FALSE,
  col = c("lemonchiffon","burlywood3", "yellow4"),
  ylim = c(0, 100),
  main = "Gender Composition by User Type",
  xlab = "User type",
  ylab = "Percentage of respondents",
  legend.text = colnames(gender_percent),
  args.legend = list(title = "Gender", x = "topright", cex = 0.5)
)

#Education by user type: 100% stacked bars
education_table = table(data$User_Type, data$Education_Level)
education_percent = prop.table(education_table, margin = 1) * 100

barplot(
  t(education_percent),
  beside = FALSE,
  col = c( "azure2","beige", "bisque", "cornsilk3", "darkseagreen4"),
  ylim = c(0, 100),
  main = "Education Composition by User Type",
  xlab = "User type",
  ylab = "Percentage of respondents",
  legend.text = colnames(education_percent),
  args.legend = list(
    title = "Education level",
    x = "topright",
    cex = 0.7
  )
)


#7. 	Are some professions represented much more often than others?
# Count professions from most to least common
profession_counts = sort(table(data$Profession), decreasing = TRUE)
# Keeping the top 10 and combine all others
top10 = profession_counts[1:min(10, length(profession_counts))]
other_count = sum(profession_counts) - sum(top10)
if (other_count > 0) {
  plot_counts = c(top10, Other = other_count)
} else {
  plot_counts = top10
}
# Reverse order so the largest bar appears at the top
plot_counts = rev(plot_counts)
# Drawing the bar chart
old_par = par(mar = c(5, 12, 4, 2))  # extra room for profession names
bar_positions = barplot(
  plot_counts,
  horiz = TRUE,
  las = 1,
  cex.names = 0.7,  # smaller category labels
  col = "steelblue",
  xlim = c(0, max(plot_counts) * 1.15),
  main = "Top 10 Professions",
  xlab = "Number of respondents"
)
# Add respondent counts beside each bar
text(
  x = plot_counts,
  y = bar_positions,
  labels = plot_counts,
  pos = 4,
  cex = 0.8
)
par(old_par)  # restore previous plot settings



#8.	Which AI tools are most commonly used?
ai_counts = as.data.frame(table(data$AI_Tool))
names(ai_counts) = c("ai_counts", "n")
ggplot(ai_counts,
       aes(x = reorder(ai_counts, n), y = n)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "AI Tools",
    x = "AI Tool",
    y = "Number of respondents"
  ) +
  theme_minimal()
  


#9. Which purposes are most common?
# Count purposes from most to least common
purpose_counts = sort(table(purposes), decreasing = TRUE)

barplot(
  rev(purpose_counts),
  horiz = TRUE,
  las = 1,
  col = "steelblue",
  main = "Respondents by AI Purpose",
  xlab = "Number of respondents",
  cex.names = 0.4
)



#10. Which tools are used for each purpose?
heatmap_data = as.data.frame(tool_purpose_table)
names(heatmap_data) = c("Tool", "Purpose", "Count")

p = ggplot(heatmap_data, aes(x = Purpose, y = Tool, fill = Count)) +
  geom_tile(color = "white") +
  geom_text(aes(label = Count), size = 3) +
  scale_fill_gradient(low = "white", high = "firebrick") +
  labs(
    title = "AI Tool Use by Purpose",
    x = "AI purpose",
    y = "AI tool"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  )

print(p)




#11. 	Do students and professionals use AI for different purposes?
# Count purposes within each user type
purpose_table = table(
  User_Type = user_type[keep],
  Purpose = purpose[keep]
)

purpose_table = as.matrix(purpose_table)
# Show a count table in the Console
print(purpose_table)
# Convert each user-type row to percentages
purpose_percent = prop.table(purpose_table, margin = 1) * 100
# Draw a 100% stacked bar chart
barplot(
  t(purpose_percent),
  beside = FALSE,
  col = c( "darkseagreen3","khaki","lightblue", "bisque", "yellow2","cornsilk3", "lightsalmon" ,"darkseagreen4"),
  ylim = c(0, 100),
  las = 1,
  main = "AI Purpose Mix by User Type",
  xlab = "User type",
  ylab = "Percentage of respondents",
  legend.text = colnames(purpose_percent),
  args.legend = list(
    title = "AI purpose",
    x = "topright",
    cex = 0.5
  )
)



#12. How many hours per day do respondents use AI? 
ai_hours = as.numeric(as.character(data$AI_Usage_Hours_Per_Day))
ai_hours = ai_hours[!is.na(ai_hours)]
# Histogram showing the full distribution
hist(
  ai_hours,
  breaks = seq(0, ceiling(max(ai_hours)), by = 1),
  main = "Daily AI Usage Hours",
  xlab = "AI usage hours per day",
  ylab = "Number of respondents",
  col = "steelblue",
  border = "white"
)

#13. Does usage differ by user type, tool, purpose, education, or country?
# Helper function: one boxplot for a chosen grouping column
make_usage_boxplot = function(group_column, x_label) {
  ggplot(
    plot_data,
    aes(
      x = .data[[group_column]],
      y = AI_Usage_Hours_Per_Day
    )
  ) +
    geom_boxplot(fill = "steelblue") +
    labs(
      title = paste("Daily AI Usage by", x_label),
      x = x_label,
      y = "AI usage hours per day"
    ) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
}

# Separate charts
make_usage_boxplot("User_Type", "User type")
make_usage_boxplot("AI_Tool", "AI tool")
make_usage_boxplot("AI_Purpose", "AI purpose")
make_usage_boxplot("Education_Level", "Education level")

#For Countries with at least 10 respondents
ggplot(
  country_data,
  aes(x = Country, y = AI_Usage_Hours_Per_Day)
) +
  geom_boxplot(fill = "darkseagreen3") +
  labs(
    title = "Daily AI Usage by Country ",
    x = "Country",
    y = "AI usage hours per day"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



#14. Are heavy users concentrated in particular ages or professions?
ggplot(data, aes(x = Age, y = AI_Usage_Hours_Per_Day)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  geom_hline(
    yintercept = 5,
    linetype = "dashed",
    color = "red"
  ) +
  labs(
    title = "Age and Daily AI Usage",
    x = "Age (years)",
    y = "AI usage hours per day"
  ) +
  theme_minimal()

# Calculate total respondents and heavy users for each profession
profession_groups = split(profession_data$Heavy, profession_data$Profession)
profession_summary = do.call(
  rbind,
  lapply(names(profession_groups), function(name) {
    values = profession_groups[[name]]
        data.frame(
      Profession = name,
      Total_Respondents = length(values),
      Heavy_Users = sum(values)
    )
  })
)
profession_summary$Heavy_Share =
  profession_summary$Heavy_Users /
  profession_summary$Total_Respondents * 100

# Bar chart: 15 professions with the most heavy users
top_professions = profession_summary[
  order(profession_summary$Heavy_Users, decreasing = TRUE),
]
top_professions = head(top_professions, 15)
top_professions$Profession = factor(
  top_professions$Profession,
  levels = top_professions$Profession[
    order(top_professions$Heavy_Users)
  ]
)
ggplot(top_professions, aes(x = Profession, y = Heavy_Users)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Professions with the Most Heavy AI Users",
    x = "Profession",
    y = "Heavy users (5+ hours per day)"
  ) +
  theme_minimal()



#15. How are monthly AI costs distributed
cost_counts = sort(table(data$Monthly_AI_Cost), decreasing = TRUE)
barplot(
  cost_counts,
  col = "steelblue",
  main = "Respondents by Monthly AI Cost",
  xlab = "Monthly AI cost",
  ylab = "Number of respondents"
)

#16. What share report no monthly AI cost?
cost = as.numeric(as.character(data$Monthly_AI_Cost))
cost = cost[!is.na(cost)]
# Count respondents with no cost and with any cost
cost_group = ifelse(cost == 0, "No cost", "Any cost")
cost_counts = table(factor(cost_group, levels = c("No cost", "Any cost")))
# Calculate percentages
cost_percent = prop.table(cost_counts) * 100
# Draw bars
bar_positions = barplot(
  cost_counts,
  col = c("grey70", "steelblue"),
  ylim = c(0, max(cost_counts) * 1.2),
  main = "Respondents with No Cost vs Any Cost",
  xlab = "Monthly AI cost",
  ylab = "Number of respondents"
)
text(
  x = bar_positions,
  y = as.numeric(cost_counts),
  labels = paste0(
    as.numeric(cost_counts), " (",
    round(as.numeric(cost_percent), 1), "%)"
  ),
  pos = 3
)


#17.	Do costs differ by tool?
group_column = "AI_Tool"  
group = trimws(as.character(data[[group_column]]))
cost = as.numeric(as.character(data$Monthly_AI_Cost))
keep = !is.na(group) & group != "" & !is.na(cost)
cost_data = data.frame(Group = group[keep],  Cost = cost[keep])
# Summarize sample size and percentage with a positive cost
group_list = split(cost_data$Cost, cost_data$Group)
cost_summary = do.call(
  rbind,
  lapply(names(group_list), function(group_name) {
    values = group_list[[group_name]]
        data.frame(
      Group = group_name,
      Sample_Size = length(values),
      Paying_Count = sum(values > 0),
      Paying_Percent = mean(values > 0) * 100
    )}))
# Plot percentage paying by group, with sample sizes labeled
ggplot(
  cost_summary,
  aes(x = Paying_Percent, y = reorder(Group, Paying_Percent))
) +
  geom_point(size = 3, color = "steelblue") +
  geom_text(
    aes(label = paste0("n=", Sample_Size)),
    hjust = -0.3,
    size = 3
  ) +
  scale_x_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 20)
  ) +
  labs(
    title = paste("Percentage Paying for AI by", group_column),
    x = "Respondents with a positive monthly cost (%)",
    y = NULL
  ) +
  theme_minimal()

# Plot costs among respondents who pay more than zero
payer_data = cost_data[cost_data$Cost > 0, ]
ggplot(payer_data, aes(x = Group, y = Cost)) +
  geom_boxplot(fill = "darkseagreen3") +
  labs(
    title = paste("Monthly AI Cost Among Payers by", group_column),
    x = group_column,
    y = "Monthly AI cost"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



#18. Are higher usage hours associated with higher monthly costs?
usage = as.numeric(as.character(data$AI_Usage_Hours_Per_Day))
cost = as.numeric(as.character(data$Monthly_AI_Cost))

plot_data = data.frame(Usage = usage, Cost = cost)
plot_data = plot_data[complete.cases(plot_data), ]

# Option 1: Usage hours versus monthly cost
ggplot(plot_data, aes(x = Usage, y = Cost)) +
  geom_jitter(width = 0, height = 1.5, alpha = 0.6, color = "steelblue") +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = "firebrick") +
  labs(
    title = "AI Usage Hours and Monthly Cost",
    x = "AI usage hours per day",
    y = "Monthly AI cost"
  ) +
  theme_minimal()



#19. Do respondents with higher monthly incomes spend more on AI?
income = as.numeric(as.character(data$Monthly_Income))
cost = as.numeric(as.character(data$Monthly_AI_Cost))

plot_data = data.frame(Income = income, Cost = cost)

# Log-transform income; adding 1 allows zero incomes to remain
plot_data$Income_Log = log10(plot_data$Income + 1)
income_breaks = c(0, 100, 500, 1000, 5000, 10000, 50000, 100000, 250000)
income_breaks = income_breaks[income_breaks <= max(plot_data$Income)]
ggplot(plot_data, aes(x = Income_Log, y = Cost)) +
  geom_jitter(width = 0, height = 1, alpha = 0.6, color = "steelblue") +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = "firebrick") +
  scale_x_continuous(
    breaks = log10(income_breaks + 1),
    labels = income_breaks
  ) +
  labs(
    title = "Monthly Income and AI Cost",
    x = "Monthly income (log-scaled; original values shown)",
    y = "Monthly AI cost",
    caption = "The trend line shows an association, not a causal effect."
  ) +
  theme_minimal()



#20. How are productivity scores distributed?
# Convert scores to numeric and remove missing values
scores = as.numeric(as.character(data$Productivity_Score))
scores = scores[!is.na(scores)]
# histogram
hist(
  scores,
  main = "Distribution of Productivity Scores",
  xlab = "Productivity score",
  ylab = "Number of respondents",
  col = "steelblue",
  border = "white"
)



#21. Do productivity scores differ by user type, tool, purpose, or usage time?
# Function to make one boxplot with sample sizes
make_productivity_boxplot = function(group_column, group_label) {
  group = trimws(as.character(data[[group_column]]))
  score = as.numeric(as.character(data$Productivity_Score))
    keep = !is.na(group) & group != "" & !is.na(score)
    plot_data = data.frame(
    Group = group[keep],
    Score = score[keep]
  )
  # Counting respondents in each group
  group_counts = as.data.frame(table(plot_data$Group))
  names(group_counts) = c("Group", "n")
  
  label_y = max(plot_data$Score) + 0.5
    ggplot(plot_data, aes(x = Group, y = Score)) +
    geom_boxplot(fill = "steelblue") +
    geom_text(
      data = group_counts,
      aes(x = Group, y = label_y, label = paste0("n=", n)),
      inherit.aes = FALSE,
      size = 3
    ) +
    coord_cartesian(ylim = c(NA, label_y + 0.5)) +
    labs(
      title = paste("Productivity Score by", group_label),
      x = group_label,
      y = "Productivity score"
    ) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
}
make_productivity_boxplot("User_Type", "User type")
make_productivity_boxplot("AI_Tool", "AI tool")
make_productivity_boxplot("AI_Purpose", "AI purpose")

usage = as.numeric(as.character(data$AI_Usage_Hours_Per_Day))
score = as.numeric(as.character(data$Productivity_Score))

usage_data = data.frame(Usage = usage, Score = score)
usage_data = usage_data[complete.cases(usage_data), ]

ggplot(usage_data, aes(x = Usage, y = Score)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  geom_smooth(method = "loess", se = TRUE, color = "firebrick") +
  labs(
    title = "Productivity Score and Daily AI Usage",
    x = "AI usage hours per day",
    y = "Productivity score"
  ) +
  theme_minimal()



#22. How do accuracy ratings vary across tools and purposes?
make_rating_chart = function(rating_column, group_column, group_label) {
  rating = trimws(as.character(data[[rating_column]]))
  group = trimws(as.character(data[[group_column]]))
  
  # Keep rows with both a rating and a group
  keep = !is.na(rating) & rating != "" &
  !is.na(group) & group != ""
  rating = rating[keep]
  group = group[keep]

  # Sort rating levels in numeric order when possible
  rating_numbers = suppressWarnings(as.numeric(rating))
  
  if (all(!is.na(rating_numbers))) {
    rating_levels = as.character(sort(unique(rating_numbers)))
  } else {
    rating_levels = sort(unique(rating))
  }
  
  rating = factor(rating, levels = rating_levels)
  
  # Count ratings within each group, then convert to percentages
  rating_table = table(
    Group = group,
    Rating = rating
  )
  
  rating_percent = prop.table(rating_table, margin = 1) * 100
 
  old_par = par(mar = c(8, 4, 4, 10), xpd = TRUE)
  barplot(
    t(rating_percent),
    beside = FALSE,
    col = hcl.colors(length(rating_levels), "Blues"),
    ylim = c(0, 100),
    las = 2,
    main = paste(rating_column, "Distribution by", group_label),
    xlab = group_label,
    ylab = "Percentage of respondents",
    legend.text = rownames(t(rating_percent)),
    args.legend = list(
      title = "Rating",
      x = "topright",
      inset = c(-0.28, 0),
      cex = 0.8,
      bty = "n"
    )
  )
  par(old_par)
}
# Accuracy ratings by AI tool and purpose
make_rating_chart("Accuracy_Rating", "AI_Tool", "AI tool")
make_rating_chart("Accuracy_Rating", "AI_Purpose", "AI purpose")



#23. How satisfied are respondents overall?
scores = as.numeric(as.character(data$Satisfaction_Score))
scores = scores[!is.na(scores)]
score_counts = table(
  factor(scores, levels = sort(unique(scores)))
)
barplot(
  score_counts,
  col = "steelblue",
  main = "Respondents by Satisfaction Score",
  xlab = "Satisfaction score",
  ylab = "Number of respondents"
)



#24. Are higher productivity scores associated with greater reported time savings?
productivity = as.numeric(as.character(data$Productivity_Score))
time_saved = as.numeric(as.character(data$Time_Saved_Hours_Per_Week))
plot_data = data.frame(
  Productivity = productivity,
  Time_Saved = time_saved
)
plot_data = plot_data[complete.cases(plot_data), ]

# Draw the scatterplot and smooth trend line
ggplot(plot_data, aes(x = Time_Saved, y = Productivity)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  geom_smooth(method = "loess", se = TRUE, color = "firebrick") +
  labs(
    title = "Productivity and Weekly Time Saved",
    x = "Time saved per week (hours)",
    y = "Productivity score"
  ) +
  theme_minimal()



#25. Do people who report saving more time also report higher satisfaction?
time_saved = as.numeric(as.character(data$Time_Saved_Hours_Per_Week))
satisfaction = as.numeric(as.character(data$Satisfaction_Score))
# Keep rows with both values present
plot_data = data.frame(
  Time_Saved = time_saved,
  Satisfaction = satisfaction
)
plot_data = plot_data[complete.cases(plot_data), ]

# Scatterplot with a smooth trend line
ggplot(plot_data, aes(x = Time_Saved, y = Satisfaction)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  geom_smooth(method = "loess", se = TRUE, color = "firebrick") +
  labs(
    title = "Weekly Time Saved and Satisfaction",
    x = "Time saved per week (hours)",
    y = "Satisfaction score"
  ) +
  theme_minimal()




#26. What share of respondents would recommend AI?
# Set the response order and count responses
response_order = c("Yes", "Maybe", "No")
responses = trimws(as.character(data$Would_Recommend))
responses = responses[!is.na(responses) & responses != ""]

response_counts = table(
  factor(responses, levels = response_order)
)
response_percent = prop.table(response_counts) * 100

bar_positions = barplot(
  response_percent,
  names.arg = response_order,
  col = "steelblue",
  ylim = c(0, max(response_percent) * 1.2),
  main = "Would Respondents Recommend AI?",
  xlab = "Recommendation",
  ylab = "Respondents (%)"
)
# Add count and percentage labels
text(
  x = bar_positions,
  y = response_percent,
  labels = paste0(
    as.integer(response_counts), " (",
    round(response_percent, 1), "%)"
  ),
  pos = 3
)




