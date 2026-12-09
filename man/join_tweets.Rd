\name{join_tweets}
\alias{join_tweets}
\title{Join two or more datasets of Twitter data}
\description{
Joins two or more datasets of tweets saved in files. Tweets can no longer be downloaded with this package: this function reads files already saved.
}
\usage{
join_tweets(names, type = c("user", "search", "stream"), 
            format = c("binary","delimited"))
}
\arguments{
   \item{names}{Names of the files containing the data.}
  \item{type}{Type of data to be readed. It can be "user" (for a user profile), "stream" (for streaming tweets) or search (for queries and/or hashtags). See details.}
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
old <- setwd(tempdir())
tweets <- cuentalo[1:5, ]
save(tweets, file = "search_tweets_first.dat")
tweets <- cuentalo[6:10, ]
save(tweets, file = "search_tweets_second.dat")
A <- join_tweets(c("first", "second"), type = "search", format = "binary")
setwd(old)
}
