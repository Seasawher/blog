import VersoExtensions.LeanBlock

-- Lean は構造体のフィールドを省略したとき、対応する `_default` 定義を参照する。
def Verso.Genre.Blog.Post.Meta.authors._default : List String := ["井上亜星"]
