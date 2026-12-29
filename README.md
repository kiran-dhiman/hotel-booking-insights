# Hotel Booking Insights

Analysis of hotel booking data in R to understand why bookings are cancelled and to predict cancellations.

## Workflow
1. Data cleaning (removing zero-guest and invalid rate records)
2. Feature creation: arrival date, total nights, total guests and revenue
3. Exploratory analysis and correlation matrix
4. Cancellation prediction using a decision tree and random forest

## Results
- Random forest accuracy: 0.838
- Key factors affecting cancellations:
1. Lead Time: Bookings made further in advance had a higher cancellation rate.
2. Average Daily Rate (ADR): Identified as one of the most important predictors.
3. Hotel Type: City Hotels had a 30.1% cancellation rate, compared with 23.5% for Resort Hotels.
4. Booking Channel: Online Travel Agents accounted for 76% of cancellations.
5. Special Requests: Cancellation rates decreased from 33.3% for bookings with no special requests to 17.1% for bookings with three requests.

## Files
- `hotel_booking_analysis project1.R`: analysis code
- `hotel_bookings_clean_r.csv`: cleaned dataset

## Tools used
R, RStudio, dplyr, ggplot2, rpart, randomForest

## Dataset
Raw data: hotel_bookings_clean_r.csv

## How to run
Download the raw dataset, set the file path and run the script in RStudio.
