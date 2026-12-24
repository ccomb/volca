- An openLCA factor whose unit gives no name is now refused with its category,
  naming the factor. It was read as having no unit, so the amount of a flow in
  grams was counted as kilograms. A direction that is neither `INPUT` nor
  `OUTPUT` is refused too, on a factor or on its category: it was read as none,
  which can turn the sign of a factor.
