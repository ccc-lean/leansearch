import Lake
open Lake DSL System

package leansearch where
  version := v!"2.0.0"

/-- `c/net.c`：Linux 上的 epoll 網路功能（其他平台只編出回報「不支援」的函式）。 -/
target net.o pkg : FilePath := do
  let oFile := pkg.buildDir / "c" / "net.o"
  let srcJob ← inputTextFile <| pkg.dir / "c" / "net.c"
  let inc ← getLeanIncludeDir
  buildO oFile srcJob #["-I", inc.toString] #["-fPIC", "-O2"] "cc"

lean_lib LeanSearch where
  moreLinkObjs := #[net.o]

@[default_target]
lean_exe leansearch where
  root := `Main

lean_exe tests where
  root := `Tests
