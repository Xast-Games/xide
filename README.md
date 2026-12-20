# Xide - an IDE for Xast

Plugins build some of their editors from repositories in `vendor/` (git submodules, with Git LFS for their assets):

```sh
git clone --recurse-submodules https://github.com/xast-platform/xide.git   # or, in an existing clone:
git submodule update --init
```

```sh
sbt xide-app/run              # build and start
sbt test                      # run the tests
sbt xide-app/installDist      # app with launchers in xide-app/target/install/xide
sbt xide-app/packageApp       # native xide launcher with a trimmed Java in xide-app/target/package/image/xide
sbt xide-app/syncDistLayout   # dist/ with bundled Temurin JDKs
```

```sh
scripts/install-linux.sh      # build and install for the current user, --uninstall to remove
scripts\install-windows.bat   # the same on Windows
```

For now I am directing all the efforts to making a 3D editor for XastGE, because I don't want to use RSyntaxTextArea and LSP for a text editor, so I am planning to rewrite its plugins to Kotlin and use [kotlin-tree-sitter](https://github.com/tree-sitter/kotlin-tree-sitter) for this; so code editor refactorings TBD are:

```java
interface CodeEditor {
    void setText(String text);
    void applyHighlight(List<HighlightSpan> spans);
    void onTextChanged(TextChangeListener listener);
}
```

```java
class HighlightSpan {
    int start;
    int end;
    TokenType type; // "keyword", "string", etc.
}
```

```java
interface LanguageEngine {
    void onTextChanged(String text);
    List<HighlightSpan> getHighlights();
}
```

```
User types
   |
Editor (UI)
   | event
Document
   |
LanguageEngine (Tree-sitter)
   |
Highlight spans
   |
Editor.applyHighlight()
```