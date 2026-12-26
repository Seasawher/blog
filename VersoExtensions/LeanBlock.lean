import VersoBlog

open Lean Elab
open Verso Doc.Elab Genre.Blog

/-- `lean` の環境名は省略時に `default` とし、各環境を最初のブロックで初期化する。 -/
@[block_expander Lean.Doc.Parser.Block.codeblock]
meta def VersoExtensions.expandLeanBlock : BlockExpander
  | .codeblock block => do
    let some name := block.name? | throwUnsupportedSyntax
    unless name.getId == `lean do throwUnsupportedSyntax
    unless (← resolveExtensionName? "code block" name) == some ``lean do throwUnsupportedSyntax

    -- `(name := ...)` は出力の名前なので、環境名の有無は位置引数だけで判定する。
    let mut args ← parseArgs block.args
    unless args.any (· matches .anon _) do
      args := args.push (.anon (.name (mkIdent `default)))
    let config ← ArgParse.parseThe LeanBlockConfig args
    let context := config.exampleContext.getId
    Hover.addCustomHover name m!"このブロックは環境 `{context}` を使います。"
    unless (exampleContextExt.getState (← getEnv)).contexts.contains context do
      discard <| leanInit { config with «show» := false } (Lean.Doc.mkVersoCodeBlockFrom .missing "")
    lean config block.content
  | _ => throwUnsupportedSyntax
