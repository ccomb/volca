- A flow named without its unit, such as "Gas, natural, in ground" in cubic
  metres, scored 0 in a method that writes one line per unit ("Gas,
  natural/kg" and "Gas, natural/m3"): it was given the kilogram line, which a
  volume cannot be converted to. It now reads the line written in a unit of
  its own dimension, when the line it was given is one it cannot convert
  from. A line it can convert from keeps serving it, and two lines of its
  dimension that disagree still give nothing rather than a guess.
