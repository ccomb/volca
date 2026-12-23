- An ILCD database with an amount that is not a number, such as `1,5`, is now
  refused, and the message names the process, the exchange and the field. The
  amount was read as zero, so its flow was missing from every score without a
  word. An exchange that states no amount at all still counts for nothing, and
  the load now says how many do. A resulting amount of zero is kept even when
  the file states the mean amount after it.
