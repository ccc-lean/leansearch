import Lake
open Lake DSL System

package leansearch where
  version := v!"2.1.0"

/-- `c/sys.c`：Linux 上的 epoll 和 inotify（其他平台只編出回報「不支援」的函式）。 -/
target sys.o pkg : FilePath := do
  let oFile := pkg.buildDir / "c" / "sys.o"
  let srcJob ← inputTextFile <| pkg.dir / "c" / "sys.c"
  let inc ← getLeanIncludeDir
  buildO oFile srcJob #["-I", inc.toString] #["-fPIC", "-O2"] "cc"

lean_lib LeanSearch where
  moreLinkObjs := #[sys.o]

@[default_target]
lean_exe leansearch where
  root := `Main

lean_exe tests where
  root := `Tests
