# Site colours: the Takahē palette from the Manu package
# (https://g-thomson.github.io/Manu/). takahe.scss repeats these values.
takahe <- setNames(as.character(Manu::get_pal("Takahe")), c("red", "navy", "blue", "sky", "sand"))
sex_colours <- c(F = takahe[["red"]], M = takahe[["blue"]])
