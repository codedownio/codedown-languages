{ codedown
, ...
}:

codedown.makeEnvironment {
  name = "harper";

  language-servers.harper.enable = true;
}
