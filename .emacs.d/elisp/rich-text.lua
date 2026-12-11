-- rich-text.lua: pandoc filter for pasting clipboard HTML as org or markdown
--
-- Drops HTML attributes, which pandoc's writers would otherwise keep: org
-- puts a heading's in a property drawer and a div's in #+attr_html, and
-- markdown can keep them as raw HTML.  Used by `rich-text-clipboard-convert'
-- in rich-text.el.
--
--   <h3 lang="en">A</h3>         =>  *** A, not a :PROPERTIES: drawer
--   <div class="x"><p>a</p></div> =>  a, not #+begin_x
--   <pre class="python">          =>  #+begin_src python, language kept

local function clear(el)
  el.attr = pandoc.Attr()
  return el
end

-- Google Docs bolds heading text with an inline style, which
-- rich-text.el turns into <b>.  Headings are bold already, so unwrap it.
--   <h2><b>Title</b></h2>  =>  ** Title, not ** *Title*
local function header(el)
  el.content = el.content:walk({
    Strong = function(s) return s.content end,
  })
  return clear(el)
end

-- Keep only the first class, which pandoc reads as the language
local function keep_language(el)
  el.attr = pandoc.Attr("", { el.classes[1] })
  return el
end

-- Divs and spans carry nothing but attributes, so unwrap them
local function unwrap(el)
  return el.content
end

return {
  {
    Header = header,
    Link = clear,
    Image = clear,
    Table = clear,
    Code = keep_language,
    CodeBlock = keep_language,
    Div = unwrap,
    Span = unwrap,
  },
}
