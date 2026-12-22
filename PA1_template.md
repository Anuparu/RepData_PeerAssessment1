---
title: "Reproducible Research: Peer Assessment 1"
output: 
  html_document:
    keep_md: true
---




```r
# Load the activity monitoring dataset
activity <- read.csv("activity.csv")

# Convert date column to Date format
activity$date <- as.Date(activity$date)

# Examine the dataset
head(activity)
```

```
##   steps       date interval
## 1    NA 2012-10-01        0
## 2    NA 2012-10-01        5
## 3    NA 2012-10-01       10
## 4    NA 2012-10-01       15
## 5    NA 2012-10-01       20
## 6    NA 2012-10-01       25
```

```r
str(activity)
```

```
## 'data.frame':	17568 obs. of  3 variables:
##  $ steps   : int  NA NA NA NA NA NA NA NA NA NA ...
##  $ date    : Date, format: "2012-10-01" "2012-10-01" ...
##  $ interval: int  0 5 10 15 20 25 30 35 40 45 ...
```

```r
dim(activity)
```

```
## [1] 17568     3
```




## What is mean total number of steps taken per day? The mean total number of steps taken per day is 10,766.19 steps, while the median is 10,765 steps. The mean and median are very close, suggesting that the distribution of total daily steps is relatively balanced around its center.


```r
# Calculate total steps taken each day
daily_steps <- aggregate(steps ~ date,
                         data = activity,
                         FUN = sum,
                         na.rm = TRUE)

# Create histogram
hist(daily_steps$steps,
     main = "Total Number of Steps Taken Each Day",
     xlab = "Total Steps",
     col = "blue",
     breaks = 10)
```

![plot of chunk unnamed-chunk-10](figure/unnamed-chunk-10-1.png)

```r
# Calculate mean and median
mean(daily_steps$steps)
```

```
## [1] 10766.19
```

```r
median(daily_steps$steps)
```

```
## [1] 10765
```



## What is the average daily activity pattern? The 5-minute interval with the highest average number of steps is interval 835, with an average of approximately 206.17 steps. This indicates that the individual is most active during this interval, which corresponds to approximately 8:35 AM.


```r
# Calculate average steps for each 5-minute interval
interval_steps <- aggregate(steps ~ interval,
                            data = activity,
                            FUN = mean,
                            na.rm = TRUE)

# Create time series plot
plot(interval_steps$interval,
     interval_steps$steps,
     type = "l",
     main = "Average Daily Activity Pattern",
     xlab = "5-Minute Interval",
     ylab = "Average Number of Steps",
     col = "blue")
```

![plot of chunk unnamed-chunk-11](figure/unnamed-chunk-11-1.png)

```r
# Identify interval with maximum average steps
interval_steps[which.max(interval_steps$steps), ]
```

```
##     interval    steps
## 104      835 206.1698
```



## Imputing missing values. The dataset contains 2,304 missing values in the steps variable. These missing values could affect the accuracy of the daily activity calculations because some 5-minute intervals do not have recorded step counts.


```r
# Count missing values
sum(is.na(activity$steps))
```

```
## [1] 2304
```

```r
# Create a copy of the original dataset
activity_imputed <- activity

# Calculate mean steps for each interval
interval_means <- aggregate(steps ~ interval,
                            data = activity,
                            FUN = mean,
                            na.rm = TRUE)

# Replace missing values with interval averages
for (i in 1:nrow(activity_imputed)) {
  if (is.na(activity_imputed$steps[i])) {
    current_interval <- activity_imputed$interval[i]

    activity_imputed$steps[i] <-
      interval_means$steps[
        interval_means$interval == current_interval
      ]
  }
}

# Verify no missing values remain
sum(is.na(activity_imputed$steps))
```

```
## [1] 0
```

```r
# Calculate total steps per day after imputation
daily_steps_imputed <- aggregate(
  steps ~ date,
  data = activity_imputed,
  FUN = sum
)

# Create histogram
hist(daily_steps_imputed$steps,
     main = "Daily Steps After Imputation",
     xlab = "Total Steps",
     col = "green",
     breaks = 10)
```

![plot of chunk unnamed-chunk-12](figure/unnamed-chunk-12-1.png)

```r
# Calculate new mean and median
mean(daily_steps_imputed$steps)
```

```
## [1] 10766.19
```

```r
median(daily_steps_imputed$steps)
```

```
## [1] 10766.19
```

```r
# Compare original and imputed results
data.frame(
  Statistic = c("Mean", "Median"),
  Original = c(mean(daily_steps$steps),
               median(daily_steps$steps)),
  Imputed = c(mean(daily_steps_imputed$steps),
              median(daily_steps_imputed$steps))
)
```

```
##   Statistic Original  Imputed
## 1      Mean 10766.19 10766.19
## 2    Median 10765.00 10766.19
```



## Are there differences in activity patterns between weekdays and weekends?


```r
# Create weekday/weekend variable
activity_imputed$day_type <- ifelse(
  weekdays(activity_imputed$date) %in%
    c("Saturday", "Sunday"),
  "weekend",
  "weekday"
)

# Convert to factor
activity_imputed$day_type <- factor(
  activity_imputed$day_type,
  levels = c("weekday", "weekend")
)

# Calculate average steps by interval and day type
activity_pattern <- aggregate(
  steps ~ interval + day_type,
  data = activity_imputed,
  FUN = mean
)

# Separate weekday and weekend data
weekday_data <- subset(
  activity_pattern,
  day_type == "weekday"
)

weekend_data <- subset(
  activity_pattern,
  day_type == "weekend"
)

# Create panel plot
par(mfrow = c(2, 1),
    mar = c(4, 4, 3, 2))

plot(weekday_data$interval,
     weekday_data$steps,
     type = "l",
     main = "Weekday Activity Pattern",
     xlab = "5-Minute Interval",
     ylab = "Average Steps",
     col = "blue")

plot(weekend_data$interval,
     weekend_data$steps,
     type = "l",
     main = "Weekend Activity Pattern",
     xlab = "5-Minute Interval",
     ylab = "Average Steps",
     col = "red")
```

![plot of chunk unnamed-chunk-13](figure/unnamed-chunk-13-1.png)

```r
par(mfrow = c(1, 1))
```

