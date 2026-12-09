\name{prepareqda}
\alias{prepareqda}
\title{Prepare Twitter data for qualitative analysis}
\description{
Converts a data frame of tweets into a table in which every tweet is a case, to be imported into a program of qualitative text analysis.
}
\usage{
prepareqda(data = data)
}
\arguments{
  \item{data}{A data frame of tweets with the structure of the former \code{rtweet} package (up to version 0.7), such as those read by \code{\link[tweetCoin]{load_tweets}}. See details.}
}
\details{
The data frame must contain the following variables: "text", "created_at", "status_id", "source", "retweet_count", "favorite_count", "geo_coords" (latitude and longitude), "user_id", "name", "screen_name", "location", "description", "status_url", "followers_count", "friends_count", "listed_count", "account_created_at", "favourites_count", "country", "statuses_count", "profile_image_url" and "is_retweet".
}
\value{
A data frame with a row for each tweet, containing the identification of the case, the text of the tweet and its characteristics, and those of its author.
}
\author{
Modesto Escobar, Department of Sociology and Communication, University of Salamanca. See \url{https://sociocav.usal.es/blog/modesto-escobar/}
}
\examples{
tweets <- data.frame(text = c("First tweet", "RT @one: First tweet"),
  created_at = "2020-10-25 11:08:29", status_id = c("1", "2"),
  source = "web", retweet_count = 1, favorite_count = 0,
  geo_coords = c("40.96 -5.66", "NA NA"),
  user_id = c("10", "20"), name = c("One", "Two"),
  screen_name = c("one", "two"), location = "Salamanca",
  description = "", status_url = "", followers_count = 10,
  friends_count = 5, listed_count = 0,
  account_created_at = "2019-01-01 00:00:00", favourites_count = 0,
  country = "Spain", statuses_count = 100, profile_image_url = "",
  is_retweet = c(FALSE, TRUE))
prepareqda(tweets)
}
