- An ILCD package's life cycle models are now read. Where a model says which
  process feeds an input, the input is linked to it, ahead of the reader's own
  choice by location and name; models that name different suppliers for one
  input leave it to that choice, and the load says so. A process taking one
  flow in at several locations is linked only where the model states which.
  Each model is kept as a product system, and the parameter values of its
  process instances become a scenario listed beside the database's, named
  after the model. An input fed by a product of another flow is linked when
  both flows share a unit, and then takes the supplier's flow, so a re-export
  writes it under that flow. A waste sent to treatment is not linked from a
  model yet: the load counts those connections.
