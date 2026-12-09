{ lib }:

maxComponents: componentLength: s:

let
  parts = lib.splitString "." s;
  componentsToAdd = maxComponents - lib.length parts;
  withMaxComponents = map padLeftZeros (parts ++ (replicate componentsToAdd "0"));

  replicate = remaining: x: if remaining <= 0 then [] else [x] ++ (replicate (remaining - 1) x);

  replicateStr = remaining: x: if remaining <= 0 then "" else x + (replicateStr (remaining - 1) x);
  padLeftZeros = s: (replicateStr (componentLength - lib.stringLength s) "0") + s;
in
  lib.concatStrings withMaxComponents
