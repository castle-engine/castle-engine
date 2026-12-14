$re = '(?m)^(\s*)([A-Za-z_][\w.]*(?:\[[^\]]*\])?)\s*([-+*])=\s*(.+?);(\s*(?://.*)?)$'
Get-ChildItem tools -Recurse -Include *.pas,*.inc,*.dpr | ForEach-Object {
  Select-String -Path $_.FullName -Pattern '^\s*[A-Za-z_][\w.\[\]]*\s*[-+*]=' |
    ForEach-Object { "{0}:{1}: {2}" -f $_.Path, $_.LineNumber, $_.Line.Trim() }
}
