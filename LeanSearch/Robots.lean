import LeanSearch.Glob

/-!
# robots.txt

照 RFC 9309 的做法：
- 依 `User-agent` 分組，挑名稱符合我們的 user-agent 的組，沒有就用 `*` 組。
- `Allow` / `Disallow` 是路徑前綴，支援 `*` 和結尾 `$`。最長的規則優先，一樣長時 `Allow` 優先。
- 另外讀 `Crawl-delay`（非標準但常見）。
-/

namespace LeanSearch

structure RobotsRule where
  allow : Bool
  pattern : String
  deriving Repr, BEq, Inhabited

structure Robots where
  rules : Array RobotsRule := #[]
  crawlDelaySec : Option Nat := none
  /-- 整個網站不准爬（例如 robots.txt 回 5xx）。 -/
  disallowAll : Bool := false
  deriving Repr, Inhabited

namespace Robots

def allowAll : Robots := {}
def denyAll : Robots := { disallowAll := true }

private structure Group where
  agents : Array String := #[]
  rules : Array RobotsRule := #[]
  delay : Option Nat := none

/-- 解析 robots.txt；`agent` 是我們的 user-agent 名稱（例如 `leansearch`）。 -/
def parse (content : String) (agent : String) : Robots := Id.run do
  let agent := agent.toLower
  let mut groups : Array Group := #[]
  let mut cur : Group := {}
  let mut lastWasAgent := false
  for raw in content.splitOn "\n" do
    let line := ((raw.splitOn "#").head!).trimAscii.toString
    if line.isEmpty then continue
    let parts := line.splitOn ":"
    if parts.length < 2 then continue
    let key := parts.head!.trimAscii.toString.toLower
    let value := (":".intercalate parts.tail!).trimAscii.toString
    if key == "user-agent" then
      if !lastWasAgent && !cur.agents.isEmpty then
        groups := groups.push cur
        cur := {}
      cur := { cur with agents := cur.agents.push value.toLower }
      lastWasAgent := true
    else
      lastWasAgent := false
      if key == "allow" || key == "disallow" then
        -- 空的 Disallow 等於全部允許，不加規則
        unless value.isEmpty do
          cur := { cur with rules := cur.rules.push { allow := key == "allow", pattern := value } }
      else if key == "crawl-delay" then
        let v := (value.splitOn ".").head!.trimAscii.toString
        cur := { cur with delay := v.toNat? }
  unless cur.agents.isEmpty do groups := groups.push cur
  -- 挑最符合的組：名稱是我們 user-agent 的一部分（例如 leansearch/0.4 含 leansearch）
  let specific := groups.filter fun g => g.agents.any fun a => a != "*" && !a.isEmpty &&
    (agent.splitOn a).length > 1
  let chosen := if specific.isEmpty then groups.filter (·.agents.contains "*") else specific
  let rules := chosen.foldl (fun acc g => acc ++ g.rules) #[]
  let delay := chosen.foldl (fun acc g => match g.delay with | some d => some d | none => acc) none
  return { rules, crawlDelaySec := delay }

/-- 一條規則是否符合路徑。`*` 是萬用字元，結尾 `$` 表示要比對到路徑結尾，否則是前綴比對。 -/
def ruleMatches (pattern path : String) : Bool :=
  if pattern.endsWith "$" then globMatch (pattern.dropEnd 1).toString path
  else globMatch (pattern ++ "*") path

/-- 路徑（含查詢字串）是否允許抓取。 -/
def allowed (r : Robots) (pathAndQuery : String) : Bool := Id.run do
  if r.disallowAll then return false
  let mut best : Option RobotsRule := none
  for rule in r.rules do
    if ruleMatches rule.pattern pathAndQuery then
      best := match best with
        | none => some rule
        | some b =>
          if rule.pattern.length > b.pattern.length then some rule
          else if rule.pattern.length == b.pattern.length && rule.allow then some rule
          else some b
  return (best.map (·.allow)).getD true

end Robots
end LeanSearch
