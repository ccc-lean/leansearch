import LeanSearch.Url

/-!
# HTML 解析

不是完整的 HTML 解析器，只做搜尋引擎需要的事：
- 抓 `<title>`、`<meta name="description">`、`<meta name="robots">`、`<link rel="canonical">`、`<base href>`。
- 抓 `<a href>` 連結（含 `rel="nofollow"` 標記）。
- 轉成純文字：去掉 script、style、註解等，區塊元素之間換行，解開 HTML 實體。
-/

namespace LeanSearch

inductive HtmlToken where
  | text (s : String)
  | startTag (name : String) (attrs : Array (String × String)) (selfClosing : Bool)
  | endTag (name : String)
  deriving Repr, BEq, Inhabited

/-- 解開 HTML 實體（常用的具名實體與數字實體）。 -/
def decodeEntities (s : String) : String := Id.run do
  if !s.contains '&' then return s
  let cs := s.toList.toArray
  let mut out : Array Char := #[]
  let mut i := 0
  while i < cs.size do
    let c := cs[i]!
    if c != '&' then
      out := out.push c
      i := i + 1
      continue
    -- 找分號，最多看 10 個字元
    let mut j := i + 1
    while j < cs.size && j < i + 12 && cs[j]! != ';' && cs[j]! != '&' && !cs[j]!.isWhitespace do
      j := j + 1
    if j < cs.size && cs[j]! == ';' then
      let name := String.ofList (cs.extract (i + 1) j).toList
      let ch? : Option Char :=
        if name.startsWith "#x" || name.startsWith "#X" then
          (name.drop 2).toString.toList.foldlM (fun (acc : Nat) (d : Char) =>
            let v := if d.isDigit then some (d.toNat - '0'.toNat)
              else if 'a' ≤ d.toLower && d.toLower ≤ 'f' then some (d.toLower.toNat - 'a'.toNat + 10)
              else none
            v.map (acc * 16 + ·)) 0 |>.map Char.ofNat
        else if name.startsWith "#" then
          (name.drop 1).toString.toNat?.map Char.ofNat
        else match name with
          | "amp" => some '&' | "lt" => some '<' | "gt" => some '>'
          | "quot" => some '"' | "apos" => some '\'' | "nbsp" => some ' '
          | "copy" => some '©' | "reg" => some '®' | "mdash" => some '—' | "ndash" => some '–'
          | "hellip" => some '…' | "laquo" => some '«' | "raquo" => some '»'
          | "lsquo" => some '‘' | "rsquo" => some '’' | "ldquo" => some '“' | "rdquo" => some '”'
          | "middot" => some '·' | "times" => some '×' | "rarr" => some '→' | "larr" => some '←'
          | _ => none
      match ch? with
      | some ch =>
        out := out.push ch
        i := j + 1
      | none =>
        out := out.push c
        i := i + 1
    else
      out := out.push c
      i := i + 1
  return String.ofList out.toList

private def isNameChar (c : Char) : Bool := c.isAlphanum || c == '-' || c == '_' || c == ':' || c == '.'

/-- 把 HTML 切成 token。`<script>`、`<style>` 的內容整段當成文字 token 交給下一層丟掉。 -/
def htmlTokens (html : String) : Array HtmlToken := Id.run do
  let cs := html.toList.toArray
  let n := cs.size
  let mut out : Array HtmlToken := #[]
  let mut text : Array Char := #[]
  let mut i := 0
  -- 找 `needle`（小寫比對）從 `from` 開始的位置
  let findCI (needle : String) (from_ : Nat) : Nat := Id.run do
    let nd := needle.toList.toArray
    let mut k := from_
    while k + nd.size ≤ n do
      let mut ok := true
      for j in [0:nd.size] do
        if cs[k + j]!.toLower != nd[j]! then
          ok := false
          break
      if ok then return k
      k := k + 1
    return n
  while i < n do
    let c := cs[i]!
    if c != '<' then
      text := text.push c
      i := i + 1
      continue
    -- 註解
    if i + 3 < n && cs[i+1]! == '!' && cs[i+2]! == '-' && cs[i+3]! == '-' then
      let e := findCI "-->" (i + 4)
      i := min n (e + 3)
      continue
    -- <!DOCTYPE …>、<?xml …?>
    if i + 1 < n && (cs[i+1]! == '!' || cs[i+1]! == '?') then
      let e := findCI ">" (i + 2)
      i := min n (e + 1)
      continue
    let closing := i + 1 < n && cs[i+1]! == '/'
    let nameStart := if closing then i + 2 else i + 1
    if nameStart ≥ n || !cs[nameStart]!.isAlpha then
      text := text.push c
      i := i + 1
      continue
    -- 送出累積的文字
    unless text.isEmpty do
      out := out.push (.text (String.ofList text.toList))
      text := #[]
    let mut j := nameStart
    while j < n && isNameChar cs[j]! do j := j + 1
    let name := (String.ofList (cs.extract nameStart j).toList).toLower
    -- 屬性
    let mut attrs : Array (String × String) := #[]
    let mut selfClosing := false
    while j < n && cs[j]! != '>' do
      let ch := cs[j]!
      if ch.isWhitespace then j := j + 1
      else if ch == '/' then
        selfClosing := true
        j := j + 1
      else
        let aStart := j
        while j < n && !cs[j]!.isWhitespace && cs[j]! != '=' && cs[j]! != '>' && cs[j]! != '/' do
          j := j + 1
        let aname := (String.ofList (cs.extract aStart j).toList).toLower
        while j < n && cs[j]!.isWhitespace do j := j + 1
        let mut value := ""
        if j < n && cs[j]! == '=' then
          j := j + 1
          while j < n && cs[j]!.isWhitespace do j := j + 1
          if j < n && (cs[j]! == '"' || cs[j]! == '\'') then
            let q := cs[j]!
            let vStart := j + 1
            j := vStart
            while j < n && cs[j]! != q do j := j + 1
            value := String.ofList (cs.extract vStart j).toList
            j := j + 1
          else
            let vStart := j
            while j < n && !cs[j]!.isWhitespace && cs[j]! != '>' do j := j + 1
            value := String.ofList (cs.extract vStart j).toList
        if aname.isEmpty then j := j + 1
        else
          selfClosing := false
          attrs := attrs.push (aname, decodeEntities value)
    i := j + 1
    if closing then
      out := out.push (.endTag name)
    else
      out := out.push (.startTag name attrs selfClosing)
      -- 原始文字元素：內容到對應的結束標籤為止
      if name == "script" || name == "style" || name == "textarea" || name == "title" then
        let e := findCI ("</" ++ name) i
        out := out.push (.text (String.ofList (cs.extract i e).toList))
        let close := findCI ">" e
        if e < n then out := out.push (.endTag name)
        i := min n (close + 1)
  unless text.isEmpty do
    out := out.push (.text (String.ofList text.toList))
  return out

structure Link where
  url : String
  text : String := ""
  nofollow : Bool := false
  deriving Repr, BEq, Inhabited

structure HtmlPage where
  title : String := ""
  description : String := ""
  text : String := ""
  links : Array Link := #[]
  canonical : Option String := none
  noindex : Bool := false
  nofollow : Bool := false
  lang : String := ""
  deriving Repr, Inhabited

def blockTags : List String :=
  ["p", "div", "br", "li", "ul", "ol", "tr", "td", "th", "table", "h1", "h2", "h3", "h4", "h5", "h6",
   "section", "article", "header", "footer", "nav", "aside", "main", "pre", "blockquote", "hr",
   "dd", "dt", "dl", "figure", "figcaption", "form", "address", "summary", "details"]

def skipTags : List String := ["script", "style", "noscript", "template", "svg", "textarea", "iframe", "object"]

private def getAttr (attrs : Array (String × String)) (k : String) : String :=
  match attrs.find? (·.1 == k) with
  | some (_, v) => v
  | none => ""

/-- 把連續空白壓成一個，空行最多留一行。 -/
def cleanText (s : String) : String := Id.run do
  let mut lines : Array String := #[]
  for line in s.splitOn "\n" do
    let words := (line.split Char.isWhitespace).toList.map (·.toString) |>.filter (!·.isEmpty)
    let l := " ".intercalate words
    if l.isEmpty then
      if !lines.isEmpty && lines.back! != "" then lines := lines.push ""
    else lines := lines.push l
  if !lines.isEmpty && lines.back! == "" then lines := lines.pop
  return "\n".intercalate lines.toList

/-- 解析 HTML 頁面。`base` 是頁面網址，用來把連結轉成絕對網址。 -/
def parseHtml (html : String) (base : Option Url := none) : HtmlPage := Id.run do
  let toks := htmlTokens html
  let mut page : HtmlPage := {}
  let mut base := base
  let mut text : Array String := #[]
  let mut skipDepth := 0
  let mut inTitle := false
  let mut titleBuf := ""
  let mut inA : Option Link := none
  let mut aText := ""
  for t in toks do
    match t with
    | .startTag name attrs selfClosing =>
      if skipTags.contains name && !selfClosing then
        skipDepth := skipDepth + 1
        continue
      if name == "title" then inTitle := true
      if blockTags.contains name then text := text.push "\n"
      if name == "html" then page := { page with lang := getAttr attrs "lang" }
      if name == "base" then
        let h := getAttr attrs "href"
        if let some b := base then
          if let some nb := b.resolve h then base := some nb
      if name == "meta" then
        let mname := (getAttr attrs "name").toLower
        let content := getAttr attrs "content"
        if mname == "description" || (getAttr attrs "property").toLower == "og:description" then
          if page.description.isEmpty then page := { page with description := cleanText content }
        if mname == "robots" then
          let c := content.toLower
          if (c.splitOn "noindex").length > 1 || (c.splitOn "none").length > 1 then
            page := { page with noindex := true }
          if (c.splitOn "nofollow").length > 1 || (c.splitOn "none").length > 1 then
            page := { page with nofollow := true }
      if name == "link" && (getAttr attrs "rel").toLower == "canonical" then
        let h := getAttr attrs "href"
        let abs := match base with
          | some b => (b.resolve h).map Url.toString
          | none => Url.normalize? h
        page := { page with canonical := abs }
      if name == "a" then
        let h := getAttr attrs "href"
        let abs := match base with
          | some b => (b.resolve h).map Url.toString
          | none => Url.normalize? h
        let rel := (getAttr attrs "rel").toLower
        inA := abs.map fun u => { url := u, nofollow := (rel.splitOn "nofollow").length > 1 }
        aText := ""
    | .endTag name =>
      if skipTags.contains name then
        if skipDepth > 0 then skipDepth := skipDepth - 1
        continue
      if name == "title" then inTitle := false
      if blockTags.contains name then text := text.push "\n"
      if name == "a" then
        if let some l := inA then
          page := { page with links := page.links.push { l with text := cleanText (decodeEntities aText) } }
        inA := none
    | .text s =>
      if skipDepth > 0 then continue
      if inTitle then
        titleBuf := titleBuf ++ s
        continue
      text := text.push (decodeEntities s)
      if inA.isSome then aText := aText ++ s
  -- 沒有結束標籤的 <a> 也收
  if let some l := inA then
    page := { page with links := page.links.push { l with text := cleanText (decodeEntities aText) } }
  return { page with title := cleanText (decodeEntities titleBuf), text := cleanText (String.join text.toList) }

end LeanSearch
