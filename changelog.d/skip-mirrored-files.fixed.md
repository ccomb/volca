- The hidden files an archive made on macOS carries are no longer taken for data.
  Such an archive holds one beside each file, or in a `__MACOSX` folder, with
  the file's extension and none of its content. An EcoSpold 2 archive with its
  datasets at the root was refused because of them, an openLCA package copied
  from a Mac too, and a SimaPro export could be taken for another format. Any
  file or folder whose name starts with a dot is now passed over the same way.
