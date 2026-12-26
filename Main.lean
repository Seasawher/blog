import Blog

open Verso Genre Blog Doc Output Html Template

private def blogTitle := "Asei's Lean Save Data"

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
          <span class="read">続きを読む <span aria-hidden="true">→</span></span>
        </div>
      </a>
    </li>
  }

private def theme (published : Array BlogPost) : Theme := { Theme.default with
  primaryTemplate := do
    return html%{
      <html lang="ja">
        <head>
          <meta charset="utf-8"/>
          <meta name="viewport" content="width=device-width, initial-scale=1"/>
          <title>{← param "title"} · {blogTitle}</title>
          {← builtinHeader}
          <link rel="stylesheet" href="assets/blog.css"/>
          <link rel="icon" href="data:,"/>
        </head>
        <body>
          <header class="masthead">
            <a class="name" href="./"><span aria-hidden="true">⊢</span> {blogTitle}</a>
            <a href="posts/">記事一覧</a>
          </header>
          <main>{← param "content"}</main>
          <footer>
            <a href="./">{blogTitle}</a>
            <span>Built with <a href="https://verso.lean-lang.org/">Verso</a></span>
          </footer>
        </body>
      </html>
    }
  pageTemplate := do
    let list ← match ← param? (α := Html) "posts" with
      | some archive => pure archive
      | none => do
        let recent ← (published.take 5).mapM entry
        pure html%{<ul class="recent">{recent}</ul>}
    return html%{<h1>{← param "title"}</h1>{← param "content"}{list}}
  archiveEntryTemplate := do
    let post : BlogPost ← param "post"
    let some original := published.find? (·.id == post.id) | return .empty
    let url := "posts/" ++ (← post.postName') ++ "/"
    return html%{
      <li><a href={url}>
        <time datetime={date post}>{date post}</time>
        <span>{original.contents.titleString}</span>
      </a></li>
    }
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
        <a class="back" href="./">← Recent posts</a>
      </article>
    }
}

def main (args : List String) : IO UInt32 :=
  let visible := posts.filter fun p => args.contains "--drafts" || p.contents.metadata.any (!·.draft)
  let published := visible.qsort fun a b => date a > date b
  let blog := Site.page (%docName? Blog.Home) (%doc? Blog.Home) (#[
    .blog "posts" (%docName? Blog.Archive) (%doc? Blog.Archive) (published.map routed),
    .static "assets" "assets"
  ] ++ published.filterMap thumbnail)
  blogMain (theme published) blog (options := args)
