- A line of a Brightway workbook now buys from the activity its `name` column
  gives, even when that activity is named exactly as its product. The name was
  ignored in that case, so a market buying from an activity named as its product
  could be linked to itself, and scored zero, when both make the product in the
  same place. Exporting to a workbook two products of one name counted in
  different units is no longer refused because one of their makers is named as
  its product. The first start reads every database again.
