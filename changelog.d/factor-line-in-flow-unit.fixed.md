- A flow named without its unit, such as "Gas, natural, in ground" in cubic
  metres, scored 0 in a method that writes one line per unit ("Gas,
  natural/kg" and "Gas, natural/m3"): it was given the kilogram line, which a
  volume cannot be converted to. It now reads the per-unit line its own unit
  converts to, when the line it was given is one it cannot be converted to.
  A line it can be converted to keeps serving it, and two per-unit lines
  that would give it different factors still give nothing rather than a
  guess: `explain-cf` calls that step ambiguous.
