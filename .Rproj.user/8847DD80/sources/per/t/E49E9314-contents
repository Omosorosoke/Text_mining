library(janeaustenr)
library(dplyr)
library(stringr)
library(tidytext)
library(tidyverse)
library(gutenbergr)


original_books <- austen_books() |> 
  group_by(book) |> 
  mutate(linenumber = row_number(),
         chapter = cumsum(str_detect(text,
                                     regex("^chapter [\\divxlc]",
                                           ignore_case = TRUE)))) |> 
  ungroup()


tidy_books <- original_books |> 
  unnest_tokens(word, text)

View(tidy_books)


data(stop_words)

tidy_books <- tidy_books |> 
  anti_join(stop_words)



View(tidy_books)


tidy_books |> 
  count(word, sort = TRUE)

tidy_books |> 
  count(word, sort = TRUE) |> 
  filter(n > 600) |> 
  mutate(word = reorder(word, n)) |> 
  ggplot(aes(n, word)) +
  geom_col() +
  labs(y = NULL)



hgwells <- gutenberg_download(c(35, 36, 5230, 159))

tidy_hgwells <- hgwells |> 
  unnest_tokens(word, text) |> 
  anti_join(stop_words)


tidy_hgwells |> 
  count(word, sort = TRUE)


bronte <- gutenberg_download(c(1260, 768, 969, 9182, 767))

tidy_bronte <- bronte |> 
  unnest_tokens(word, text) |> 
  anti_join(stop_words)


tidy_bronte |> count(word, sort = TRUE)


?pivot_wider()


frequency <- bind_rows(mutate(tidy_bronte, author = "Brontё Sisters"),
                       mutate(tidy_hgwells, author = "H.G. Wells"),
                       mutate(tidy_books, author = "Jane Austen")) 
 






