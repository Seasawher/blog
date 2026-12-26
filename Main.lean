import Blog

open Verso Genre Blog Doc Output Html Template

private def blogTitle := (%doc? Blog.Home).titleString
private def postsPerPage := 5

private def pageName (n : Nat) := s!"page-{n}"

private def pageUrl (n : Nat) :=
  if n == 1 then "./" else pageName n ++ "/"

-- 日本語だけのタイトルは Verso の URL 生成時に空になるため、
-- URL にはモジュール名を使い、表示には原稿のタイトルを使う。
private def routed (post : BlogPost) : BlogPost :=
  { post with contents.titleString := post.id.getPrefix.getString!.toLower }

private def date (post : BlogPost) : String :=
  (post.contents.metadata.map (·.date.toIso8601String)).getD ""

private def postUrl (post : BlogPost) (md : Post.Meta) : String :=
  "posts/" ++ defaultPostName md.date (routed post).contents.titleString ++ "/"

-- サムネイルは原稿と同じ場所から読み、生成した記事の隣に置く。
private def thumbnail (post : BlogPost) : Option Dir := do
  let md ← post.contents.metadata
  let image ← md.featuredImage
  guard ((System.FilePath.mk image.src).fileName == some image.src)
  let source := Lean.modToFilePath "." post.id.getPrefix "lean"
  return .static (postUrl post md ++ image.src) (source.withFileName image.src)

private def entry (post : BlogPost) : Template := do
  let some md := post.contents.metadata | return .empty
  let url := postUrl post md
  let image : Post.FeaturedImage := match md.featuredImage with
    | some img => { img with src := url ++ img.src }
    | none => { src := "assets/placeholder.svg", alt := "" }
  return html%{
    <li>
      <a class="entry" href={url}>
        <img class="thumbnail" src={image.src} alt={image.alt} width="480" height="270"/>
        <div>
          <time datetime={date post}>{date post}</time>
          <h2>{post.contents.titleString}</h2>
          {md.subtitle.map (fun s => html%{<p>{s}</p>}) |>.getD .empty}
        </div>
      </a>
    </li>
  }

private def postList (published : Array BlogPost) (page count : Nat) : Template := do
  let start := (page - 1) * postsPerPage
  let items ← (published.extract start (start + postsPerPage)).mapM entry
  let list := html%{<ul class="post-list">{items}</ul>}
  if count ≤ 1 then return list
  let prev := if page > 1 then html%{<a href={pageUrl (page - 1)}>← 前のページ</a>} else .empty
  let next := if page < count then html%{<a href={pageUrl (page + 1)}>次のページ →</a>} else .empty
  return list ++ html%{
    <nav class="pagination" aria-label="ページ送り">
      {prev}<span aria-current="page">{s!"{page} / {count}"}</span>{next}
    </nav>
  }

private def theme : Theme := { Theme.default with
  primaryTemplate := do
    let title : Html ← param "title"
    let isPost := (← param? (α := Post.Meta) "metadata").isSome
    let title := if isPost then title ++ .text (" · " ++ blogTitle) else title
    let name := html%{
      <a class="name" href="./">
        <img src="assets/mark.svg" alt="" width="224" height="224"/>
        {blogTitle}
      </a>
    }
    return html%{
      <html lang="ja">
        <head>
          <meta charset="utf-8"/>
          <meta name="viewport" content="width=device-width, initial-scale=1"/>
          <meta name="theme-color" content="#0186a2"/>
          <title>{title}</title>
          {← builtinHeader}
          <link rel="stylesheet" href="assets/blog.css"/>
          <link rel="icon" type="image/png" sizes="64x64" href="assets/favicon.png"/>
        </head>
        <body>
          <header class={if isPost then "masthead compact" else "masthead"}>
            <div class="wrap">{if isPost then name else html%{<h1>{name}</h1>} }</div>
          </header>
          <main class="wrap">{← param "content"}</main>
          <footer>
            <div class="wrap">
              <a href="./">{blogTitle}</a>
              <span>Built with <a href="https://verso.lean-lang.org/">Verso</a></span>
            </div>
          </footer>
        </body>
      </html>
    }
  archiveEntryTemplate := pure .empty
  postTemplate := do
    let md : Post.Meta ← param "metadata"
    let day := md.date.toIso8601String
    return html%{
      <article>
        <header>
          <time datetime={day}>{day}</time>
          <h1>{← param "title"}</h1>
        </header>
        {← param "content"}
        <a class="back" href="./">← トップへ</a>
      </article>
    }
}

private def outputDir (args : List String) (dir : System.FilePath := ({} : Config).destination) :
    System.FilePath :=
  match args with
  | "--output" :: path :: rest => outputDir rest path
  | _ :: rest => outputDir rest dir
  | [] => dir

def main (args : List String) : IO UInt32 := do
  let visible := posts.filter fun p => args.contains "--drafts" || p.contents.metadata.any (!·.draft)
  let published := visible.qsort fun a b => date a > date b
  let count := (published.size + postsPerPage - 1) / postsPerPage
  let home := %doc? Blog.Home
  let mut layout := theme.override #[] ⟨postList published 1 count, id⟩
  let mut dirs : Array Dir := #[
    .blog "posts" `posts default (published.map routed),
    .static "assets" "assets"
  ]
  for n in [2:count + 1] do
    let name := pageName n
    dirs := dirs.push (.page name (.num (%docName? Blog.Home) n) home #[])
    layout := layout.override #[name] ⟨postList published n count, id⟩
  let blog := Site.page (%docName? Blog.Home) home (dirs ++ published.filterMap thumbnail)
  let status ← blogMain layout blog (options := args)
  -- Verso は .blog ごとに索引も生成する。記事一覧はトップページに集約する。
  if status == 0 then
    IO.FS.removeFile (outputDir args / "posts" / "index.html")
  return status
