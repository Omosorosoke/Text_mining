library(tidyverse)

install.packages("lobstr")
library(lobstr)
View(mpg)

View(mpg)

ggplot(data = mpg, mapping = aes(x = displ, y = hwy)) +
  geom_point() +
  geom_smooth( mapping = aes(group = drv), se = FALSE, position = "jitter")

ggplot(data = mpg, mapping = aes(x = displ, y = hwy)) +
  geom_point(aes(color = drv), position = "jitter") +
  geom_smooth( mapping = aes(group = drv, color = drv), se = FALSE, position = "jitter")

ggplot(data = mpg, mapping = aes(x = displ, y = hwy)) +
  geom_point(aes(color = drv), position = "jitter") +
  geom_smooth( se = FALSE, position = "jitter")


ggplot(data = mpg, mapping = aes(x = displ, y = hwy)) +
  geom_point(aes(color = drv), position = "jitter") +
  geom_smooth(aes(linetype = drv), se = FALSE)

?geom_smooth()


acca <- read_csv("SDS Data Science Professional specimen exam - question 1, appendix 2.csv")

glimpse(acca)


glimpse(acca)
# put the date in proper format
# Confirm if merchant_category, currencey, payment method, email domain, device_type, product type,  is suiatble as character or factor

acca <- acca |> 
  mutate(across(
    c("merchant_category", "payment_method", "shipping_country","currency", "billing_country","product_type", "channel", "device_type", "email_domain"), forcats::as_factor)
  ) # Did you notice that the "as_factor" function from the forcats package is without the bracket ()

acca <- acca |> mutate(
  transaction_date = mdy(transaction_date)
) 

glimpse(acca)

acca |> count(shipping_country, sort = TRUE) 

acca |> count(payment_method, sort = TRUE)

summary(acca)

acca <- acca |> mutate(
  across(c("actual_fraud", "customer_age", "is_vip", "predicted_fraud", "card_present", "is_new_device", "is_cross_border", "is_new_device", "txn_count_1h", "txn_count_24h", "prev_chargebacks_12m"), as.integer)
)

na <- acca |> summarise(
  across(
    everything(), \(x) sum(is.na(x))
))


acca |> count(predicted_fraud, .drop = FALSE, sort = TRUE)


install.packages("rio")
library(rio)

titanic <- titanic <-  import("https://ai.lange-analytics.com/data/Titanic.csv")
View(titanic)

glimpse(titanic)

titanic <- titanic |> janitor::clean_names()

titanic <- titanic |> mutate(
  age = as.integer(age)
)

head(titanic)
xtabs(~ survived + pclass, data = titanic)
glimpse(titanic)


df <- data.frame(runif(3), runif(3))
names(df) <- c(1, 2)
glimpse(df)

df$3 <- c(1, 2)
glimpse(df)
View(df)
x <- runif(1e6)
y <-  list(x, x, x)


a <- c(1, 5, 3, 2)
 b <- a 
b[[1]] <- 10

y <- x 
library(lobstr)
lobstr::obj_addr(y)
y <-  x

x <- c(1, 2, 3)

Non-syntactic names 
?Reserved


`_abc` <- 1
  `_abc`

"_abc" <- 1
"_abc"

a <- 1:10
b <- a
c <- b

d <- 1:10

lobstr::obj_addr(c)
lobstr::obj_addr(b)
lobstr::obj_addr(d)

mean
base::mean
get("mean")
match.fun("mean")
lobstr::obj_addr(match.fun("mean"))

?make.names()

x <- c(1, 2, 3)
y <- x

y[[3]] <- 4

lobstr::obj_addr(x)
lobstr::obj_addr(y)
x
y


# R objects are  immutable
# Note the difference between names and values
# Values refer to content of an object
# The name is simply a label that is bind to the value

x

x <- c(1, 2, 3)
cat(base::tracemem(x), "\n")

y <- x
y[[3]] <- 4L
y
y

y[[3]] <- 5L
untracemem(x)

x
