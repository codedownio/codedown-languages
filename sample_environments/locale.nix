{ codedown
, ...
}:

codedown.makeEnvironment {
  name = "locale";

  kernels.bash.enable = true;

  environment.locale = "de_DE.UTF-8";
}
