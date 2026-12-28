{ callPackage
, lib

, harper
, hunspellDicts

# Leave Harper's own spelling rules off when the hunspell spellchecker is also running,
# so a misspelled word isn't flagged twice. SplitWords counts: it flags unknown words that
# split into two dictionary words, so plain typos get suggestions like "mi spelled".
, spellCheckMarkdown ? true
, spellCheckTypst ? true
}:

let
  common = callPackage ../../kernels/common.nix {};

  # Shares the spellchecker's extra words (Typst, LaTeX, ...), so Harper doesn't flag them either
  dictionary = callPackage ../spellchecker/dictionary.nix { inherit hunspellDicts; };

  icon = ./harper-64x64.png;
  iconMonochrome = ./harper-monochrome.svg;

  # Harper picks its parser from the document's language ID, so Markdown and Typst get one
  # entry each rather than one entry covering both extensions.
  mkConfig = { name, extensions, attrs, languageId, spellCheck }: let
    # Relative paths resolve against the workspace root, so these persist in the user's home
    harperSettings = {
      linters.SpellCheck = spellCheck;
      linters.SplitWords = spellCheck;
      linters.UseTitleCase = false;
      userDictPath = ".codedown/harper/dictionary.txt";
      fileDictPath = ".codedown/harper/file-dictionaries/";
      # Harper merges the workspace dictionary with the user and file ones. We don't otherwise use it, so
      # point it at the read-only default word list. (Its "Add to workspace dictionary" action will fail;
      # the user dictionary above is the one to add words to.)
      workspaceDictPath = "${dictionary}/words.txt";
      ignoredLintsPath = ".codedown/harper/ignored-lints/";
    };
  in {
    inherit name extensions attrs icon;
    inherit (harper) version;
    display_name = "Harper";
    description = "Grammar checking with Harper";
    icon_monochrome = iconMonochrome;
    type = "stream";
    notebook_suffix = ".grammar";
    args = ["${harper}/bin/harper-ls" "--stdio"];
    initialization_options = harperSettings;
    workspace_configuration.harper-ls = harperSettings;
    language_id = languageId;
  };

  configs = [
    (mkConfig { name = "harper-markdown"; extensions = ["md" "ipynb"]; attrs = ["markdown"]; languageId = "markdown"; spellCheck = spellCheckMarkdown; })
    (mkConfig { name = "harper-typst"; extensions = ["typ"]; attrs = ["typst"]; languageId = "typst"; spellCheck = spellCheckTypst; })
  ];

  meta = harper.meta // {
    inherit icon iconMonochrome;
    displayName = "Harper ${harper.version}";
    category = "Language servers";
    hidden = true;
  };

in

(common.writeTextDirWithMeta meta "lib/codedown/language-servers/codedown-harper.yaml" (lib.generators.toYAML {} configs)).overrideAttrs (_old: {
  passthru = {
    languageServerNames = map (x: x.name) configs;
  };
})
