\name{load_tweets}
\alias{load_tweets}
\title{Import CSV Twitter data}
\description{
Reads Twitter data previously saved in a file. Tweets can no longer be downloaded with this package: this function reads files already saved.
}
\usage{
load_tweets(name, type = c("user","search","stream"), format = c("binary","delimited"))
}
\arguments{
  \item{name}{Name of CSV file containing the data.}
  \item{type}{Type of data to be readed. Default = "user" (for a user profile), other options are "stream" (for streaming tweets) and search (for queries and/or hashtags). See details.}
  \item{format}{Format of the file, "binary" for binary format (.dat), "delimited" for delimited text file (.csv).}
}
\details{
Files must be in the working directory and be named as former versions of the package saved them: "user_tweets_", "search_tweets_" or "stream_tweets_" (according to \code{type}), followed by the name and the extension ".dat" (binary) or ".csv" (delimited).
}
\value{
A data frame of Twitter data.
}
\author{
Jose L.A. Berrocal,  University of Salamanca. See \url{http://berrocal.usal.es/}.
}
\examples{
data(cuentalo)
tweets <- head(cuentalo)
old <- setwd(tempdir())
save(tweets, file = "user_tweets_cuentalo.dat")
rm(tweets)
load_tweets("cuentalo", type = "user", format = "binary") # Creates "tweets"
setwd(old)
}
