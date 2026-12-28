{ runCommand
, hunspellDicts
}:

# The en_US hunspell dictionary plus the words in ./extra-words.txt, so common technical terms
# (Typst, LaTeX, Jupyter, ...) aren't flagged. Produces $out/en_US.aff and $out/en_US.dic for
# hunspell, plus $out/words.txt (the bare word list) for Harper.

let
  base = "${hunspellDicts.en-us}/share/hunspell";

in

runCommand "codedown-hunspell-en-us" {} ''
  mkdir -p $out
  ln -s ${base}/en_US.aff $out/en_US.aff

  # Drop comments and blank lines from the extra words
  grep -v -e '^#' -e '^[[:space:]]*$' ${./extra-words.txt} > extra
  cp extra $out/words.txt

  # The first line of a .dic file is the (approximate) word count; keep it accurate
  tail -n +2 ${base}/en_US.dic > words
  cat extra >> words
  wc -l < words | tr -d ' ' > $out/en_US.dic
  cat words >> $out/en_US.dic
''
