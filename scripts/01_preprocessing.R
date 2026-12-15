# Load the dataset

hotel <- read.csv("data/H2.csv",
                  strip.white = TRUE,
                  na.strings = c("", "NA"))

raw_n <- nrow(hotel)
raw_columns <- ncol(hotel)

dim(hotel)
names(hotel)
str(hotel)
summary(hotel)

for (column in names(hotel)) {
  if (is.character(hotel[[column]])) {
    hotel[[column]] <- trimws(hotel[[column]])
  }
}


# Check missing values

anyNA(hotel)

sum(is.na(hotel))

colSums(is.na(hotel))

colSums(hotel == "NULL", na.rm = TRUE)

colSums(hotel == "", na.rm = TRUE)

missing_summary <- data.frame(
  Column = names(hotel),
  NA_Count = colSums(is.na(hotel)),
  Empty_Count = colSums(hotel == "", na.rm = TRUE),
  NULL_Count = colSums(hotel == "NULL", na.rm = TRUE)
)

View(missing_summary)


# Check duplicate rows

sum(duplicated(hotel))

sum(duplicated(hotel) |
      duplicated(hotel, fromLast = TRUE))

# Identical rows are retained because
# there is no unique booking ID.


# Check invalid rows

invalid_summary <- data.frame(
  Issue = c(
    "Zero guests",
    "Zero nights",
    "Negative Adults",
    "Negative Children",
    "Negative Babies",
    "Negative LeadTime",
    "Negative WeekNights",
    "Negative WeekendNights",
    "Negative ADR",
    "Invalid IsCanceled"
  ),
  
  Count = c(
    sum(hotel$Adults + hotel$Children +
          hotel$Babies == 0, na.rm = TRUE),
    
    sum(hotel$StaysInWeekendNights +
          hotel$StaysInWeekNights == 0,
        na.rm = TRUE),
    
    sum(hotel$Adults < 0, na.rm = TRUE),
    sum(hotel$Children < 0, na.rm = TRUE),
    sum(hotel$Babies < 0, na.rm = TRUE),
    sum(hotel$LeadTime < 0, na.rm = TRUE),
    sum(hotel$StaysInWeekNights < 0, na.rm = TRUE),
    sum(hotel$StaysInWeekendNights < 0, na.rm = TRUE),
    sum(hotel$ADR < 0, na.rm = TRUE),
    sum(!hotel$IsCanceled %in% c(0, 1))
  )
)

View(invalid_summary)

write.csv(invalid_summary,
          "results/invalid_summary.csv",
          row.names = FALSE)


# Check outliers

summary(hotel$ADR)
summary(hotel$LeadTime)
summary(hotel$Adults)
summary(hotel$Children)
summary(hotel$Babies)

boxplot(hotel$ADR, main = "ADR Outliers")

boxplot(hotel$LeadTime, main = "Lead Time Outliers")


# Handle missing Country values

hotel$Country[is.na(hotel$Country)] <- "Unknown"

hotel$Country[hotel$Country == ""] <- "Unknown"

hotel$Country[hotel$Country == "NULL"] <- "Unknown"

sum(hotel$Country == "Unknown")


# Remove missing values

before <- nrow(hotel)

hotel <- na.omit(hotel)

removed_missing <- before - nrow(hotel)

sum(is.na(hotel))
nrow(hotel)


# Remove bookings with zero adults

before <- nrow(hotel)

hotel <- hotel[hotel$Adults > 0, ]

removed_adults <- before - nrow(hotel)

sum(hotel$Adults == 0)
nrow(hotel)


# Create TotalGuests

hotel$TotalGuests <- hotel$Adults +
  hotel$Children +
  hotel$Babies


# Create TotalNights

hotel$TotalNights <- hotel$StaysInWeekendNights +
  hotel$StaysInWeekNights

before <- nrow(hotel)

hotel <- hotel[hotel$TotalNights > 0, ]

removed_nights <- before - nrow(hotel)


# Handle ADR outliers

min(hotel$ADR)
max(hotel$ADR)

boxplot(hotel$ADR, main = "ADR Outliers")

before <- nrow(hotel)

hotel <- hotel[hotel$ADR != 5400, ]

removed_adr_extreme <- before - nrow(hotel)


before <- nrow(hotel)

hotel <- hotel[hotel$ADR > 10, ]

removed_adr_low <- before - nrow(hotel)

boxplot(hotel$ADR, main = "ADR After Cleaning")


# Convert arrival month into a number

hotel$ArrivalMonthNum <- match(
  hotel$ArrivalDateMonth,
  month.name
)

View(hotel)

dim(hotel)

colSums(is.na(hotel))


# Columns excluded from model training:
# ReservationStatus
# ReservationStatusDate
# AssignedRoomType
# BookingChanges
# DaysInWaitingList
# ADR
# DepositType


# Validation summary

validation_summary <- data.frame(
  Check = c(
    "Missing NA values",
    "Missing Country",
    "Zero Adults",
    "Negative LeadTime",
    "Invalid IsCanceled",
    "Invalid ArrivalMonthNum",
    "Invalid TotalGuests"
  ),
  
  Count = c(
    sum(is.na(hotel)),
    sum(hotel$Country == "NULL" | hotel$Country == ""),
    sum(hotel$Adults == 0),
    sum(hotel$LeadTime < 0),
    sum(!hotel$IsCanceled %in% c(0, 1)),
    sum(!hotel$ArrivalMonthNum %in% 1:12),
    sum(hotel$TotalGuests <= 0)
  )
)

View(validation_summary)


# Cleaning log

cleaning_log <- data.frame(
  Operation = c(
    "Missing values",
    "Zero adults",
    "Zero nights",
    "ADR equal to 5400",
    "ADR less than or equal to 10"
  ),
  
  Removed_Rows = c(
    removed_missing,
    removed_adults,
    removed_nights,
    removed_adr_extreme,
    removed_adr_low
  )
)

View(cleaning_log)


# Cleaning summary

cleaning_summary <- data.frame(
  Original_Rows = raw_n,
  Cleaned_Rows = nrow(hotel),
  Removed_Rows = raw_n - nrow(hotel),
  Original_Columns = raw_columns,
  Final_Columns = ncol(hotel)
)

View(cleaning_summary)


# Data dictionary

descriptions <- c(
  IsCanceled = "Booking cancellation status: 0 = No, 1 = Yes",
  
  LeadTime = "Number of days between booking and arrival",
  
  ArrivalDateYear = "Year of scheduled arrival",
  
  ArrivalDateMonth = "Month of scheduled arrival",
  
  ArrivalDateWeekNumber = "Week number of arrival",
  
  ArrivalDateDayOfMonth = "Day of the month of arrival",
  
  StaysInWeekendNights = "Number of scheduled weekend nights",
  
  StaysInWeekNights = "Number of scheduled weekday nights",
  
  Adults = "Number of adult guests",
  
  Children = "Number of children",
  
  Babies = "Number of babies",
  
  Meal = "Type of meal package",
  
  Country = "Country of origin of the guest",
  
  MarketSegment = "Booking market segment",
  
  DistributionChannel = "Booking distribution channel",
  
  IsRepeatedGuest = "Repeated guest status: 0 = No, 1 = Yes",
  
  PreviousCancellations = "Number of previous canceled bookings",
  
  PreviousBookingsNotCanceled = "Number of previous non-canceled bookings",
  
  ReservedRoomType = "Originally reserved room type",
  
  AssignedRoomType = "Room type assigned to the guest",
  
  BookingChanges = "Number of booking changes",
  
  DepositType = "Type of deposit",
  
  Agent = "Travel agency ID",
  
  Company = "Company ID",
  
  DaysInWaitingList = "Number of days on the waiting list",
  
  CustomerType = "Type of customer",
  
  ADR = "Average daily rate",
  
  RequiredCarParkingSpaces = "Number of requested parking spaces",
  
  TotalOfSpecialRequests = "Number of special requests",
  
  ReservationStatus = "Final reservation status",
  
  ReservationStatusDate = "Date of reservation status",
  
  TotalGuests = "Total number of adults, children and babies",
  
  TotalNights = "Total number of scheduled nights",
  
  ArrivalMonthNum = "Arrival month as a number from 1 to 12"
)

data_dictionary <- data.frame(
  Column = names(hotel),
  Data_Type = sapply(hotel, class),
  Description = descriptions[names(hotel)]
)

View(data_dictionary)


# Export cleaned dataset and results

write.csv(hotel,
          "data/H2_cleaned.csv",
          row.names = FALSE)

write.csv(cleaning_summary,
          "results/cleaning_summary.csv",
          row.names = FALSE)

write.csv(missing_summary,
          "results/missing_summary.csv",
          row.names = FALSE)

write.csv(validation_summary,
          "results/validation_summary.csv",
          row.names = FALSE)

write.csv(cleaning_log,
          "results/cleaning_log.csv",
          row.names = FALSE)

write.csv(data_dictionary,
          "documentation/data_dictionary.csv",
          row.names = FALSE)