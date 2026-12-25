import Blog.Home
import Blog.Archive
import Blog.Posts.Jealous

open Verso Genre Blog Doc

def posts : Array BlogPost := #[
  { id := %docName? Blog.Posts.Jealous, contents := %doc? Blog.Posts.Jealous }
]
