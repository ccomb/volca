- `explain-cf` no longer says that a flow adds nothing to the score when the
  impact category writes its factors by place, as a water scarcity method does
  by country. It says that the score depends on where the flow occurs, or why
  the flow's unit converts to none of these factors. When the category also
  writes a factor for everywhere else, it says that a place's own factor
  applies instead, and whether the place is where the flow occurs or only the
  one a process states on its line. `get_flow_factors`, the
  `regionalFactorCount` of an answer and the `match_kind` of a contributing flow
  also count the factors a flow reaches by its CAS number, and those only a line
  that states its place reads.
