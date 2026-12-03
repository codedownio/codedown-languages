{ codedown
, ...
}:

# The spellchecker options used to live under language-servers.spellchecker. Make sure
# environments that still set them evaluate.
codedown.makeEnvironment {
  name = "spellchecker-legacy";

  language-servers.spellchecker.enable = true;
  language-servers.spellchecker.typst.checkLineComments = true;
}
