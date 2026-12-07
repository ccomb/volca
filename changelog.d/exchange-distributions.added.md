- Each exchange keeps how its amount may vary, as its source states it, in
  EcoSpold 1, EcoSpold 2, SimaPro CSV and Brightway workbooks: a lognormal,
  normal, triangular or uniform distribution. It is kept relative to the
  amount, so it follows the amount when an allocation or a copy scales it, and
  an activity's exchanges show it in a new `spread` field, in the numbers of
  the amount, as a parameter's uncertainty (wire revision 139). A distribution
  that does not read leaves the amount fixed and is named in the loading
  warnings; an ILCD database says how many of its exchanges state one, which
  is not read from ILCD yet.
