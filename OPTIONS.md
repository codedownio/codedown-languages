## environment\.extraNix

**Extra Nix**

Arbitrary Nix expression that evaluates to a derivation, which will be joined into the environment\. The expression has “pkgs” in scope, an imported Nixpkgs package set\.



*Type:*
string (nix)



*Default:*

```nix
""
```



*Example:*

```nix
''
  with pkgs;
  symlinkJoin {
    name = "extra-packages";
    paths = [ hello cowsay ];
  }
''
```



## environment\.grammarChecker\.enable



**Grammar checker**

Check grammar in Markdown and Typst with Harper\.



*Type:*
boolean



*Default:*

```nix
true
```



## environment\.spellchecker\.markdown\.enable



**Spellcheck Markdown**

Check spelling in Markdown files and notebooks (\.md, \.ipynb)\.



*Type:*
boolean



*Default:*

```nix
true
```



## environment\.spellchecker\.typst\.enable



**Spellcheck Typst**

Check spelling in Typst files (\.typ)\.



*Type:*
boolean



*Default:*

```nix
true
```



## environment\.spellchecker\.typst\.checkBlockComments



**Include block comments**

Also check the prose inside Typst block comments (/\* … \*/)\.



*Type:*
boolean



*Default:*

```nix
false
```



## environment\.spellchecker\.typst\.checkLineComments



**Include line comments**

Also check the prose inside Typst line comments (// …)\.



*Type:*
boolean



*Default:*

```nix
false
```



## exporters\.latex\.engine



**TeX engine**

The TeX engine that compiles the document\.



*Type:*
one of “pdflatex”, “xelatex”, “lualatex”



*Default:*

```nix
"pdflatex"
```



## exporters\.latex\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "latex"
]
```



## exporters\.latex\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "tex"
]
```



## exporters\.latex\.lsp\.texlab\.enable



**Enable texlab language server**



*Type:*
boolean



*Default:*

```nix
true
```



## exporters\.latex\.texliveScheme



**TeX Live scheme**

The TeX Live scheme to use, as an attribute of pkgs\.texlive\.pkgs\.\*



*Type:*
one of “scheme-small”, “scheme-medium”, “scheme-full”



*Default:*

```nix
"scheme-medium"
```



## exporters\.nbconvert\.texliveScheme



**TeX Live scheme**

The TeX Live scheme to use, as an attribute of pkgs\.texlive\.combined\.\*



*Type:*
value “scheme-full” (singular enum)



*Default:*

```nix
"scheme-full"
```



## exporters\.pandoc\.engine



**TeX engine**

The TeX engine that compiles PDF and Beamer exports\.



*Type:*
one of “pdflatex”, “xelatex”, “lualatex”



*Default:*

```nix
"pdflatex"
```



## exporters\.pandoc\.texliveScheme



**TeX Live scheme**

The TeX Live scheme to use, as an attribute of pkgs\.texlive\.pkgs\.\*



*Type:*
one of “scheme-small”, “scheme-medium”, “scheme-full”



*Default:*

```nix
"scheme-full"
```



## exporters\.typst\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "typst"
]
```



## exporters\.typst\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "typ"
]
```



## exporters\.typst\.lsp\.tinymist\.enable



**Enable tinymist language server**



*Type:*
boolean



*Default:*

```nix
true
```



## exporters\.typst\.lsp\.tinymist\.formatter



**Typst formatter**

Which formatter tinymist uses\.



*Type:*
one of “typstyle”, “typstfmt”, “none”



*Default:*

```nix
"typstyle"
```



## kernels\.R\.backend



**Kernel backend**

Ark is Posit’s newer R kernel and supports the debugger\. IRkernel is the classic R kernel, with rich output through the repr package\.



*Type:*
one of “ark”, “irkernel”



*Default:*

```nix
"ark"
```



## kernels\.R\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "r"
  "R"
]
```



## kernels\.R\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "r"
]
```



## kernels\.R\.lsp\.air\.enable



**Enable Air formatter**

Air is a fast R formatter from Posit\. It only formats, so pair it with languageserver for completions, hovers and diagnostics\.



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.R\.lsp\.languageserver\.enable



**Enable languageserver**



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.R\.misc\.enableVariableInspector



**Enable the variable inspector**

This will show a summary of the currently defined variables in the UI\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.bash\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "bash"
]
```



## kernels\.bash\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "sh"
  "bash"
]
```



## kernels\.bash\.lsp\.bash-language-server\.enable



**Enable Bash language server**



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.bash\.misc\.enableVariableInspector



**Enable the variable inspector**

This will show a summary of the currently defined variables in the UI\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.clojure\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "clojure"
]
```



## kernels\.clojure\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "clj"
]
```



## kernels\.clojure\.lsp\.clojure-lsp\.enable



**Enable clojure-lsp language server**



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.clojure\.misc\.enableVariableInspector



**Enable the variable inspector**

This will show a summary of the currently defined variables in the UI\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.coq\.coqPackages



**Coq packages set**



*Type:*
one of “coqPackages”, “coqPackages_8_10”, “coqPackages_8_11”, “coqPackages_8_12”, “coqPackages_8_13”, “coqPackages_8_14”, “coqPackages_8_15”, “coqPackages_8_16”, “coqPackages_8_17”, “coqPackages_8_18”, “coqPackages_8_19”, “coqPackages_8_20”, “coqPackages_8_7”, “coqPackages_8_8”, “coqPackages_8_9”, “coqPackages_9_0”, “coqPackages_9_1”, “coqPackages_9_2”, “coqPackages_9_3”



*Default:*

```nix
"coqPackages"
```



## kernels\.coq\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "coq"
]
```



## kernels\.coq\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "v"
]
```



## kernels\.cpp\.flavor



**C++ flavor**



*Type:*
one of “c++17”, “c++20”, “c++23”, “c++2c”, “gnu++17”, “gnu++20”, “gnu++23”, “gnu++2c”



*Default:*

```nix
"c++23"
```



## kernels\.cpp\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "cpp"
]
```



## kernels\.cpp\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "cpp"
  "hpp"
  "cxx"
  "hxx"
  "c"
  "h"
]
```



## kernels\.cpp\.lsp\.clangd\.enable



**Enable clangd language server**



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.cpp\.lsp\.clangd\.debug



**Clangd: enable debug output**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.cpp\.lsp\.clangd\.super-debug



**Clangd: enable verbose debug output**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.go\.go\.gocache



**Value of GOCACHE environment variable**



*Type:*
string



*Default:*

```nix
"/home/.gocache"
```



## kernels\.go\.goPackage



**Go version**



*Type:*
one of “go”, “go_1_26”, “go_1_27”



*Default:*

```nix
"go"
```



## kernels\.go\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "go"
]
```



## kernels\.go\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "go"
]
```



## kernels\.go\.lsp\.gopls\.enable



**Enable gopls language server**



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.go\.lsp\.gopls\.debug



**Gopls: enable debug output**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.go\.lsp\.gopls\.formatter



**Go formatter**

Which formatter gopls uses\.



*Type:*
one of “gofmt”, “gofumpt”



*Default:*

```nix
"gofmt"
```



## kernels\.go\.lsp\.gopls\.super-debug



**Gopls: enable verbose debug output**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.haskell\.enableHlintOutput



**Enable hlint warnings in Jupyter kernel output\. Normally you don’t want this because it is provided by haskell-language-server\.**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.haskell\.ghcPackage



**GHC version**



*Type:*
one of “ghc94”, “ghc96”, “ghc98”, “ghc910”, “ghc912”



*Default:*

```nix
"ghc910"
```



## kernels\.haskell\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "haskell"
]
```



## kernels\.haskell\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "hs"
]
```



## kernels\.haskell\.lsp\.haskell-language-server\.enable



**Enable haskell-language-server**



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.haskell\.lsp\.haskell-language-server\.debug



**Haskell-language-server: enable debug output**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.haskell\.lsp\.haskell-language-server\.formattingProvider



**Haskell formatter**

Which formatter haskell-language-server uses\.



*Type:*
one of “ormolu”, “fourmolu”, “stylish-haskell”, “none”



*Default:*

```nix
"ormolu"
```



## kernels\.haskell\.lsp\.haskell-language-server\.super-debug



**Haskell-language-server: enable verbose debug output**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.java\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "java"
]
```



## kernels\.java\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "java"
]
```



## kernels\.java\.jdkPackage



**JDK version**

JShell’s handling of snippets improves with newer releases, so the default is whatever Nixpkgs calls the current JDK\.



*Type:*
one of “jdk”, “jdk17”, “jdk21”, “jdk23”, “jdk24”, “jdk25”



*Default:*

```nix
"jdk"
```



## kernels\.java\.lsp\.jdtls\.enable



**Enable the Eclipse JDT language server**

JDT LS compiles whole Java files, and a cell of loose statements is not one, so this answers for \.java files in the environment rather than for notebook cells\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.java\.lsp\.jdtls\.debug



**Eclipse JDT language server: debug output**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.java\.lsp\.jdtls\.notebookProxy



**Answer for notebook cells as well as files**

Runs the language server behind java-notebook-language-server, which projects cells into a document the compiler accepts and maps positions back\. Without it the server answers for \.java files only, because a cell of loose statements is not a compilation unit\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.java\.lsp\.jdtls\.signatureHelp



**Offer signature help while typing a call**

Names the parameters of the method being called, in a widget at the cursor\. Java’s completion list already spells out every overload, so turn this off if the two together are more noise than help\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.java\.misc\.loadExtensions



**Load kernel extensions from the classpath**

JJava scans every jar on the classpath for kernel extensions at startup, and again whenever the classpath grows\. Turn this off to skip the scan if startup is slow with a large package selection\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.javascript\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "javascript"
  "js"
]
```



## kernels\.javascript\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "js"
  "mjs"
  "cjs"
]
```



## kernels\.javascript\.lsp\.typescript-language-server\.enable



**Enable the TypeScript language server**



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.javascript\.lsp\.typescript-language-server\.checkJs



**Report type errors in JavaScript cells**

The kernel type checks JavaScript as well as TypeScript, so this keeps the editor’s diagnostics in step with what the kernel will accept\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.javascript\.lsp\.typescript-language-server\.debug



**TypeScript language server: debug output**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.javascript\.nodejsPackage



**Node\.js version**



*Type:*
one of “nodejs”, “nodejs_22”, “nodejs_24”



*Default:*

```nix
"nodejs"
```



## kernels\.julia\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "julia"
]
```



## kernels\.julia\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "jl"
]
```



## kernels\.julia\.juliaPackage



**Julia version**



*Type:*
one of “julia”, “julia_112”, “julia_112-bin”, “julia_113”, “julia_113-bin”



*Default:*

```nix
"julia"
```



## kernels\.julia\.lsp\.LanguageServer\.enable



**Enable LanguageServer language server**



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.julia\.lsp\.LanguageServer\.debug



**Log debug messages to stderr**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.julia\.lsp\.LanguageServer\.index



**Auto-index packages when building environment**



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.julia\.misc\.enableVariableInspector



**Enable the variable inspector**

This will show a summary of the currently defined variables in the UI\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.julia\.precompile



**Precompile Julia environment for faster imports**

In some cases, precompilation can make the build fail, so turning this off can help\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.lean4\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "lean4"
  "lean"
]
```



## kernels\.lean4\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "lean"
]
```



## kernels\.lean4\.lsp\.lean\.enable



**Enable Lean language server**



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.lua\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "lua"
]
```



## kernels\.lua\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "lua"
]
```



## kernels\.lua\.lsp\.lua-language-server\.enable



**Enable Lua language server**



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.lua\.lsp\.lua-language-server\.format



**Enable formatting**

Format Lua code with EmmyLuaCodeStyle, which is built into lua-language-server\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.lua\.misc\.enableVariableInspector



**Enable the variable inspector**

This will show a summary of the currently defined variables in the UI\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.octave\.extraJupyterConfig



**Extra Jupyter configuration**



*Type:*
string



*Default:*

```nix
''
  # use Qt as the default backend for plots
  # c.OctaveKernel.plot_settings = dict(backend='qt')
''
```



## kernels\.octave\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "octave"
]
```



## kernels\.octave\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "m"
]
```



## kernels\.octave\.misc\.enableVariableInspector



**Enable the variable inspector**

This will show a summary of the currently defined variables in the UI\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.postgres\.enable



**Enable PostgreSQL kernel**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.postgres\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "postgres"
]
```



## kernels\.postgres\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "sql"
]
```



## kernels\.python3\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "python3"
  "python"
]
```



## kernels\.python3\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "py"
]
```



## kernels\.python3\.lsp\.basedpyright\.enable



**Enable basedpyright language server**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.python3\.lsp\.basedpyright\.diagnosticSeverityOverrides



**basedpyright rule severities**

Severity for individual rules, overriding the type checking mode, e\.g\. reportUnusedExpression = “none”\. A pyrightconfig\.json or pyproject\.toml in the project folder replaces both the type checking mode and the rule severities\.



*Type:*
attribute set of (one of “none”, “hint”, “information”, “warning”, “error”)



*Default:*

```nix
{ }
```



## kernels\.python3\.lsp\.basedpyright\.disableLanguageServices



**Disable basedpyright’s language services**

Use basedpyright for diagnostics only, without its completions, hovers, and other features\.



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.python3\.lsp\.basedpyright\.typeCheckingMode



**basedpyright type checking mode**

How strict basedpyright is\. A pyrightconfig\.json or pyproject\.toml in the project folder replaces both the type checking mode and the rule severities\.



*Type:*
one of “off”, “basic”, “standard”, “strict”, “recommended”, “all”



*Default:*

```nix
"standard"
```



## kernels\.python3\.lsp\.flake8\.enable

**Enable Flake8 language server**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.python3\.lsp\.jedi\.enable



**Enable Jedi language server**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.python3\.lsp\.microsoft\.enable



**Enable Microsoft Python language server**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.python3\.lsp\.pycodestyle\.enable



**Enable pycodestyle language server**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.python3\.lsp\.pylint\.enable



**Enable Pylint language server**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.python3\.lsp\.pyrefly\.enable



**Enable Pyrefly language server**



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.python3\.lsp\.pyrefly\.disableLanguageServices



**Disable Pyrefly’s language services**

Use Pyrefly for diagnostics only, without its completions, hovers, and other features\.



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.python3\.lsp\.pyrefly\.typeCheckingMode



**Pyrefly type checking mode**

How strict Pyrefly is\. “auto” migrates a mypy or Pyright config found in the project, and otherwise uses “basic”\. A pyrefly\.toml or a \[tool\.pyrefly] section in pyproject\.toml takes precedence\.



*Type:*
one of “auto”, “off”, “basic”, “legacy”, “default”, “strict”, “all”



*Default:*

```nix
"auto"
```



## kernels\.python3\.lsp\.pyright\.enable



**Enable Pyright language server**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.python3\.lsp\.pyright\.diagnosticSeverityOverrides



**Pyright rule severities**

Severity for individual rules, overriding the type checking mode, e\.g\. reportUnusedExpression = “none”\. A pyrightconfig\.json or pyproject\.toml in the project folder replaces both the type checking mode and the rule severities\.



*Type:*
attribute set of (one of “none”, “information”, “warning”, “error”)



*Default:*

```nix
{ }
```



## kernels\.python3\.lsp\.pyright\.disableLanguageServices



**Disable Pyright’s language services**

Use Pyright for diagnostics only, without its completions, hovers, and other features\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.python3\.lsp\.pyright\.typeCheckingMode



**Pyright type checking mode**

How strict Pyright is\. A pyrightconfig\.json or pyproject\.toml in the project folder replaces both the type checking mode and the rule severities\.



*Type:*
one of “off”, “basic”, “standard”, “strict”



*Default:*

```nix
"basic"
```



## kernels\.python3\.lsp\.python-language-server\.enable



**Enable python-language-server language server**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.python3\.lsp\.python-lsp-server\.enable



**Enable python-lsp-server language server**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.python3\.lsp\.python-lsp-server\.formatter



**Python formatter**

Which formatter python-lsp-server uses\.



*Type:*
one of “autopep8”, “yapf”, “black”, “ruff”, “none”



*Default:*

```nix
"autopep8"
```



## kernels\.python3\.lsp\.ruff\.enable



**Enable Ruff language server**

Linting, formatting and import sorting\. It provides no completions or hovers, so pair it with another language server\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.python3\.misc\.enableVariableInspector



**Enable the variable inspector**

This will show a summary of the currently defined variables in the UI\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.python3\.misc\.permitUserSite



**Permit user site-packages**

Skip setting the PYTHONNOUSERSITE variable\. This will allow your Python code to import local packages (e\.g\. from ~/\.local/lib)\. This is useful if you want to use pip to install Python packages independently of Nix\.



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.python3\.python3Package



**Python interpreter**



*Type:*
one of “python3”, “python312”, “python313”, “python314”, “pypy3”



*Default:*

```nix
"python3"
```



## kernels\.ruby\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "ruby"
]
```



## kernels\.ruby\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "rb"
]
```



## kernels\.ruby\.lsp\.solargraph\.enable



**Enable Solargraph language server**



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.ruby\.lsp\.solargraph\.formatting



**Format Ruby code with rubocop**



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.ruby\.lsp\.solargraph\.rubocopYaml



**YAML configuration for the rubocop reporter**



*Type:*
string (yaml)



*Default:*

```nix
''
  # Disable whitespace-related rules that don't play well with notebooks
  Layout/EmptyLines:
    Enabled: false
  Layout/LeadingEmptyLines:
    Enabled: false
  Layout/TrailingEmptyLines:
    Enabled: false
  
  # This one seems to appear randomly
  Style/FrozenStringLiteralComment:
    Enabled: false
''
```



## kernels\.ruby\.misc\.enableVariableInspector



**Enable the variable inspector**

This will show a summary of the currently defined variables in the UI\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.ruby\.rubyPackage



**Ruby version**



*Type:*
one of “ruby”, “ruby_3_4”



*Default:*

```nix
"ruby"
```



## kernels\.rust\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "rust"
]
```



## kernels\.rust\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "rs"
  "rlib"
]
```



## kernels\.rust\.lsp\.rust-analyzer\.enable



**Rust-analyzer: enable**



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.rust\.lsp\.rust-analyzer\.debug



**Rust-analyzer: debug output**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.rust\.lsp\.rust-analyzer\.typeHints



**Rust-analyzer: type hints**

Show the inferred type of a let binding inline, after the variable name\.



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.rust\.misc\.enableVariableInspector



**Enable the variable inspector**

This will show a summary of the currently defined variables in the UI\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.rust\.rustPackage



**Rust version**



*Type:*
one of “rust”, “rust_1_100”, “rust_1_99”



*Default:*

```nix
"rust"
```



## kernels\.typescript\.interface\.attrs



**Notebook attributes**

Notebook cells that have these attributes will match this kernel, allowing it to run the code\.



*Type:*
list of string



*Default:*

```nix
[
  "typescript"
  "ts"
]
```



## kernels\.typescript\.interface\.extensions



**File extensions**

Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell\.



*Type:*
list of string



*Default:*

```nix
[
  "ts"
  "tsx"
]
```



## kernels\.typescript\.lsp\.typescript-language-server\.enable



**Enable the TypeScript language server**



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.typescript\.lsp\.typescript-language-server\.checkJs



**Report type errors in JavaScript cells**

The kernel type checks JavaScript as well as TypeScript, so this keeps the editor’s diagnostics in step with what the kernel will accept\.



*Type:*
boolean



*Default:*

```nix
true
```



## kernels\.typescript\.lsp\.typescript-language-server\.debug



**TypeScript language server: debug output**



*Type:*
boolean



*Default:*

```nix
false
```



## kernels\.typescript\.nodejsPackage



**Node\.js version**



*Type:*
one of “nodejs”, “nodejs_22”, “nodejs_24”



*Default:*

```nix
"nodejs"
```



## name



This option has no description\.



*Type:*
string



*Default:*

```nix
"codedown-environment"
```



## shells\.bash\.enable



Enable the Bash shell\.



*Type:*
boolean



*Default:*

```nix
false
```



## shells\.fish\.enable



Enable the Fish shell\.



*Type:*
boolean



*Default:*

```nix
false
```



## shells\.zsh\.enable



Enable the ZSH shell\.



*Type:*
boolean



*Default:*

```nix
false
```



## shells\.zsh\.powerline



Enable Powerline in the ZSH shell\.



*Type:*
boolean



*Default:*

```nix
false
```


