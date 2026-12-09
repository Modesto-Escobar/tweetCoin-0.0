load_tweets <- function(name, type = c("user", "search", "stream"), format = c("binary","delimited")) {
  if (format[1] == 'binary') extension <- ".dat" 
  else  if (format[1] == "delimited") extension <- ".csv"
  
  if (type[1] == "user") output_file_name <- paste0("user_tweets_", name, extension)
  else if (type[1] == "search") output_file_name <- paste0("search_tweets_", name, extension)
  else if (type[1] == "stream") output_file_name <- paste0("stream_tweets_", name, extension)
  
  if (format[1] == "binary") load(output_file_name, .GlobalEnv)
  else if (format[1] == "delimited") {
    tweets<-read_tweets_csv(output_file_name)
    return(tweets)
  }
}

prepare <- function(data=data, info=c("fields", "cotweets", "inform"), original= TRUE, quote=FALSE, retweet=FALSE) {
  if ("fields" %in% info) fields <- c("status_id","screen_name","text","created_at","is_quote", "is_retweet") else fields <- NULL
  if ("cotweets" %in% info) cotweets <- c("quoted_screen_name", "retweet_screen_name") else cotweets <- NULL
  if ("inform" %in% info) inform <- c("followers_count", "friends_count", "statuses_count", "location") else inform <- NULL
  Inform <- c("followers", "following", "statuses", "location")
  data$intro <- ifelse(data$is_quote==FALSE & data$is_retweet==FALSE & original==TRUE, TRUE, FALSE)
  data$intro <- ifelse((data$is_quote==quote & quote==TRUE) | (data$is_retweet==retweet & retweet==TRUE), TRUE, data$intro)
  newdata <- data[data$intro, c(fields, cotweets, inform)]
  newdata$date  <- as.POSIXct(newdata$created_at)
  newdata$text  <- ifelse(newdata$is_retweet, paste0("RT @", newdata$retweet_screen_name, ": ", newdata$text), newdata$text)
  newdata$text  <- ifelse(newdata$is_quote  , paste0("RT @", newdata$quoted_screen_name, ": ", newdata$text), newdata$text)
  names(newdata) <- sub("^screen_name","author", names(newdata))
  newdata <- newdata[,c("status_id","author","text","date",inform)]
  names(newdata)[5:dim(newdata)[2]] <- Inform
  return(newdata)
}

prepareqda <- function(data=data) {
  newdata <- data.frame("Caso #" = "", "Caso" = "", "Variable" = "TWEET_TEXT", "Parrafo" = "1", "No de resultados" = "0", "NO_CODES" = "")
  newdata <- cbind (newdata, data[,c("text", "created_at", "status_id", "source", "retweet_count", "favorite_count", "geo_coords")])
  names(newdata)[7:dim(newdata)[2]] <- c("Texto", "TWEET_DATE", "TWEET_ID", "SOURCE", "RETWEETS", "FAVORITES", "LONGITUDE")
  
  newdata <- cbind(newdata, data[, c("geo_coords", "user_id", "name", "screen_name")])
  
  names(newdata)[14:dim(newdata)[2]] <- c("LATITUDE", "USER_ID", "USER_NAME", "SCR_NAME")
  
  fields <- c("location", "description", "status_url", "followers_count", "friends_count", "listed_count", "account_created_at", "favourites_count", 
              "country", "statuses_count", "profile_image_url", "name", "is_retweet")
  
  newdata <- cbind(newdata, data[,fields])
  
  names(newdata)[18:dim(newdata)[2]] <- c("LOCATION", "DESC", "URL", "FOLLOWERS", "FRIENDS", "LISTED", "USER_DATE", "USER_FAV", "TIMEZONE","TWEETS", "IMAGE", "NOMBRE", "T_RT")
  
  newdata$TIMEZONE <- "null"
  
  newdata$T_RT <- ifelse(newdata$T_RT, "RT", "Tweet")
  
  newdata$Caso.. <- row.names(newdata)
  newdata$Caso   <- paste("Case: ", row.names(newdata))
 
  
  # geo_coords holds latitude and longitude, either as a list (binary files)
  # or as two values separated by a space (delimited files)
  coords <- vapply(data$geo_coords, function(x) {
    if (is.character(x)) x <- strsplit(x, " ")[[1]]
    x <- as.character(x[1:2])
    ifelse(is.na(x), "NA", x)
  }, character(2))
  newdata$LATITUDE  <- coords[1, ]
  newdata$LONGITUDE <- coords[2, ]
  return(newdata)
}

join_tweets <- function(names, type = c("user", "search", "stream"), format = c("binary","delimited")) {
  
  number_profiles <- length(names)
  
  
  if (number_profiles >1)
  {
    if (format[1] == 'binary') extension <- ".dat" 
    else  if (format[1] == "delimited") extension <- ".csv"
    
    for (jj in 1:number_profiles)
    {
      
      
      if (type[1] == "user") output_file_name <- paste0("user_tweets_", names[jj], extension)
      else if (type[1] == "search") output_file_name <- paste0("search_tweets_", names[jj], extension)
      else if (type[1] == "stream") output_file_name <- paste0("stream_tweets_", names[jj], extension)
      
      if (format[1] == "binary") 
      {
        load(output_file_name)
      }
      else if (format[1] == "delimited") 
      {
        tweets<-read_tweets_csv(output_file_name)
      }
      
      if (jj == 1)
      {
        tweets_tmp <- tweets
      }
      else if (jj > 1)
      {
        tweets_tmp <- rbind(tweets_tmp, tweets)
      }
      
      
      rm(tweets)
      
      
      
      
    }
    
    tweets <- tweets_tmp
    rm(tweets_tmp)
    return(tweets)
  }
  else
  {
    print ("The number of profiles must be greater than 2")
  }
  
}

join_tweets_file <- function(file = "users.txt", type = c("user", "search", "stream"), format = c("binary","delimited")) {
  
  names <- read.table(file)
  number_profiles <- nrow(names)
  
  
  if (number_profiles >1)
  {
    if (format[1] == 'binary') extension <- ".dat" 
    else  if (format[1] == "delimited") extension <- ".csv"
    
    for (jj in 1:number_profiles)
    {
      
      if (type[1] == "user") output_file_name <- paste0("user_tweets_", names[jj,], extension)
      else if (type[1] == "search") output_file_name <- paste0("search_tweets_", names[jj,], extension)
      else if (type[1] == "stream") output_file_name <- paste0("stream_tweets_", names[jj,], extension)
      
      if (format[1] == "binary") 
      {
        load(output_file_name)
      }
      else if (format[1] == "delimited") 
      {
        tweets<-read_tweets_csv(output_file_name)
      }
      
      if (jj == 1)
      {
        tweets_tmp <- tweets
      }
      else if (jj > 1)
      {
        tweets_tmp <- rbind(tweets_tmp, tweets)
      }
      
      
      rm(tweets)
      
      
      
      
    }
    
    tweets <- tweets_tmp
    rm(tweets_tmp)
    return(tweets)
  }
  else
  {
    print ("The number of profiles must be greater than 2")
  }
  
}

# Reads CSV files of tweets saved with former versions of the package
read_tweets_csv <- function(file) {
  tweets <- read.csv(file, colClasses = "character", na.strings = c("", "NA"),
                     encoding = "UTF-8", check.names = FALSE, stringsAsFactors = FALSE)
  ids <- grepl("_id$", names(tweets))
  dates <- grepl("_at$", names(tweets))
  # identifiers are kept as text; the "x" prefix protecting them is removed
  tweets[ids] <- lapply(tweets[ids], function(x) gsub("\\bx(?=[0-9])", "", x, perl = TRUE))
  tweets[dates] <- lapply(tweets[dates], function(x)
    as.POSIXct(sub("T", " ", x), tz = "UTC", format = "%Y-%m-%d %H:%M:%S"))
  other <- !ids & !dates
  tweets[other] <- lapply(tweets[other], type.convert, as.is = TRUE)
  return(tweets)
}
