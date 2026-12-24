- An ILCD database with an amount that is not a number, such as `1,5`, is now
  refused, and the message names the process, the exchange and the field. Such
  an amount was read as zero, so its flow was missing from every score without a
  word. An exchange that states no amount, or an empty one, still counts for
  nothing, and the load now says how many do. A resulting amount of zero is kept
  even when the file states the mean amount after it. The first start reads
  every database again, since a cache may hold one of these zeros.
