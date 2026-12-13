# lazard2-final_project.R
#STA 145 Final Project, Activity 3.1: Upload your Data into R

# Step 3: load the tidyverse
library(readr)

# Step 4: set the working directory and load the data

data<-read_delim("data.csv")

#Step 5: run the three checks
dim(data)
names(data)
summary(data)

# calculate standard deviation
sd(data$deaths, na.rm=TRUE)
sd(data$population, na.rm=TRUE)
sd(data$renewable_energy, na.rm=TRUE)

# Calculate deaths per 100,000 people
# Population is measured in millions
data$deaths_per_100k <- (data$deaths / data$population) * 0.1

# Linear regression
linear_model <- lm(deaths_per_100k ~ renewable_energy, data=data)
summary(linear_model)

# Plot
plot(data$renewable_energy, data$deaths_per_100k,
     xlab="Renewable Energy (%)",
     ylab="Deaths per 100,000 People",
     main="Renewable Energy vs. Disaster Death Rate")

# Calculate means
meanx <- mean(data$renewable_energy, na.rm=TRUE)
meany <- mean(data$deaths_per_100k, na.rm=TRUE)

# Add mean lines
abline(v=meanx, col="black")
abline(h=meany, col="black")

# Add regression line
abline(linear_model, col="red")


# Plot the residuals
hist(residuals(linear_model))
plot(data$renewable_energy, residuals(linear_model))

# Add a horizontal line at zero to indicate the baseline
abline(h = 0, col = "red")




# test removing arizona and nevada
data_cut <- data[data$unique != "az" & data$unique != "nv", ]

mean(data_cut$deaths_per_100k)


lm2 <- lm(deaths_per_100k ~ renewable_energy, data=data_cut)
summary(lm2)

# Plot
plot(data_cut$renewable_energy, data_cut$deaths_per_100k,
     xlab="Renewable Energy (%)",
     ylab="Deaths per 100,000 People",
     main="Renewable Energy vs. Disaster Death Rate")

# Calculate means
meanx <- mean(data_cut$renewable_energy, na.rm=TRUE)
meany <- mean(data_cut$deaths_per_100k, na.rm=TRUE)

# Add mean lines
abline(v=meanx, col="black")
abline(h=meany, col="black")

# Add regression line
abline(lm2, col="red")


# Plot the residuals
hist(residuals(lm2))
plot(data_cut$renewable_energy, residuals(lm2))

# Add a horizontal line at zero to indicate the baseline
abline(h = 0, col = "red")
