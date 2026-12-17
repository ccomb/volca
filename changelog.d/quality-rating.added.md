- A process carries the data quality rating an expert gives it, criterion by
  criterion: the precision and the representativeness of its inventory values
  and of the datasets it includes, and the representativeness of its data
  connections, each from 1.0 to 4.0 by halves or 5.0, the last three "not
  applicable" too for a process linked to no other dataset. It is set with
  `setQualityRating` on a process, or `qualityRating` when one is written
  (`set_quality_rating` in the assistant tools and in pyvolca), and read back as
  `qualityRating` (`ActivityDetail.quality_rating`, wire revision 153). An ILCD
  export writes a complete rating in the data quality rating extension of the
  format, and the ILCD reader reads it back; a rating left incomplete, or a
  format with no place for it, is said in the export's notes. A primary profile
  of the Environmental Footprint 4.0 states no quality in its review, whose
  ratings the export writes "Not applicable"; a process rated 5.0 is written
  with its rating, and the notes warn that an EF checker may refuse it.
