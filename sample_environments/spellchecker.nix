{ codedown
, ...
}:

# The spellchecker and grammar checker are on by default; this turns on the optional Typst
# comment checks too.
codedown.makeEnvironment {
  name = "spellchecker";

  environment.spellchecker.typst.checkLineComments = true;
  environment.spellchecker.typst.checkBlockComments = true;
}
