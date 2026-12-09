\name{join_tweets_file}
\alias{join_tweets_file}
\title{Join two ore more datasets through a .txt file.}
\description{
Joins two or more datasets of tweets saved in files, whose names are listed in a .txt file. Tweets can no longer be downloaded with this package: this function reads files already saved.
}
\usage{
join_tweets_file(file = "users.txt",
                type = c("user", "search", "stream"),
                format = c("binary","delimited"))
}
\arguments{
  \item{file}{A .txt file containing the names of the files to be joined.}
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
save(tweets, file = "user_tweets_first.dat")
tweets <- cuentalo[6:10, ]
save(tweets, file = "user_tweets_second.dat")
write.table(c("first", "second"), file = "users.txt",
            row.names = FALSE, col.names = FALSE)
A <- join_tweets_file("users.txt", type = "user", format = "binary")
setwd(old)
}
