hotel <- read.csv("data/H2_cleaned.csv")


dim(hotel)
summary(hotel)


cancellation_summary <- table(hotel$IsCanceled)

View(cancellation_summary)

barplot(cancellation_summary,
        names.arg = c("Not Canceled", "Canceled"),
        col = c("steelblue", "tomato"),
        main = "Cancellation Frequency",
        ylab = "Number of Bookings")


hist(hotel$LeadTime,
     breaks = 30,
     col = "steelblue",
     main = "Lead Time Distribution",
     xlab = "Lead Time (Days)",
     ylab = "Number of Bookings")


boxplot(hotel$LeadTime[hotel$IsCanceled == 0],
        hotel$LeadTime[hotel$IsCanceled == 1],
        names = c("Not Canceled", "Canceled"),
        col = c("steelblue", "tomato"),
        main = "Lead Time vs Cancellation",
        ylab = "Lead Time (Days)",
        xlab = "Cancellation")


hist(hotel$ADR,
     breaks = 30,
     col = "steelblue",
     main = "ADR Distribution",
     xlab = "Average Daily Rate",
     ylab = "Number of Bookings")


deposit_summary <- table(hotel$DepositType, hotel$IsCanceled)

View(deposit_summary)




deposit_rates <- aggregate(hotel$IsCanceled,
                           list(hotel$DepositType), mean)

barplot(deposit_rates$x * 100,
        names.arg = deposit_rates$Group.1,
        col = "tomato",
        main = "Cancellation Rate by Deposit Type",
        xlab = "Deposit Type",
        ylab = "Canceled Bookings (%)")


monthly_bookings <- table(hotel$ArrivalMonthNum)

barplot(monthly_bookings,
        col = "steelblue",
        main = "Bookings by Scheduled Arrival Month",
        xlab = "Arrival Month (1 = January)",
        ylab = "Number of Bookings")


plot(hotel$LeadTime, hotel$ADR,
     col = "steelblue",
     main = "Lead Time vs Average Daily Rate",
     xlab = "Lead Time (Days)",
     ylab = "Average Daily Rate")


segment_summary <- table(hotel$IsCanceled, hotel$MarketSegment)

barplot(segment_summary,
        names.arg = c("Aviation", "Compl.", "Corporate", "Direct",
                      "Groups", "Offline TA", "Online TA"),
        beside = TRUE,
        col = c("steelblue", "tomato"),
        legend = c("Not Canceled", "Canceled"),
        args.legend = list(x = "topleft"),
        main = "Booking Status by Market Segment",
        ylab = "Number of Bookings")


segment_rates <- aggregate(hotel$IsCanceled,
                           list(hotel$MarketSegment), mean)

dotchart(segment_rates$x * 100,
         labels = segment_rates$Group.1,
         main = "Cancellation Rate by Market Segment",
         xlab = "Canceled Bookings (%)")


monthly_adr <- aggregate(hotel$ADR,
                         list(hotel$ArrivalMonthNum), mean)

plot(monthly_adr$Group.1, monthly_adr$x,
     type = "b",
     col = "steelblue",
     main = "Average Daily Rate by Arrival Month",
     xlab = "Arrival Month (1 = January)",
     ylab = "Mean ADR")

customer_rates <- aggregate(hotel$IsCanceled,
                            list(hotel$CustomerType), mean)

barplot(customer_rates$x * 100,
        names.arg = customer_rates$Group.1,
        col = "tomato",
        main = "Cancellation Rate by Customer Type",
        xlab = "Customer Type",
        ylab = "Canceled Bookings (%)")


repeated_rates <- aggregate(hotel$IsCanceled,
                            list(hotel$IsRepeatedGuest), mean)

barplot(repeated_rates$x * 100,
        names.arg = c("New Guest", "Repeated Guest"),
        col = "tomato",
        main = "Cancellation Rate by Repeated Guest",
        xlab = "Guest Type",
        ylab = "Canceled Bookings (%)")


monthly_rates <- aggregate(hotel$IsCanceled,
                           list(hotel$ArrivalMonthNum), mean)

plot(monthly_rates$Group.1, monthly_rates$x * 100,
     type = "b",
     col = "steelblue",
     main = "Monthly Cancellation Rate",
     xlab = "Arrival Month (1 = January)",
     ylab = "Canceled Bookings (%)")