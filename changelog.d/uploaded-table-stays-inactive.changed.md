- An uploaded table of synonyms, compartments or units is as it was left when
  the engine starts again: loaded if it was loaded, unloaded if it was not. It
  used to be loaded at every start, even one never loaded or just unloaded, and
  could change the scores. A table uploaded before this version is still loaded
  at the start, until it is unloaded.
- An uploaded table whose name and folder are both taken by tables of the
  configuration is listed as `<folder>-uploaded`. It used to replace the
  configured one.
