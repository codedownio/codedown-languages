{ codedown
, ...
}:

codedown.makeEnvironment {
  name = "julia113";

  kernels.julia.enable = true;
  kernels.julia.juliaPackage = "julia_113";
  kernels.julia.packages = ["JSON3" "Plots"];
}
