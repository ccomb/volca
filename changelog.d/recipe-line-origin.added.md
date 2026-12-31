- **A process that a model computes says where each of its numbers comes from.**
  For each line of its recipe: the formula as it is written, its value, every
  cell it read with its source, the exception that sets this process apart when
  there is one, and the supplier or the flow it reaches, or why it gives
  nothing. `GET /db/{db}/recipes/lines?process_id=…`, the tool
  `get_recipe_lines`, `volca database recipes lines` and
  `client.get_recipe_lines()` (wire revision 170).
