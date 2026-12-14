$re = '(?m)^(\s*)([A-Za-z_][\w.]*(?:\[[^\]]*\])?)\s*([-+*])=\s*(.+?);(\s*(?://.*)?)$'
$utf8 = New-Object System.Text.UTF8Encoding $false
Get-ChildItem tools -Recurse -Include *.pas,*.inc,*.dpr | ForEach-Object {
  $t = [IO.File]::ReadAllText($_.FullName)
  $n = [regex]::Replace($t, $re, '$1$2 := $2 $3 ($4);$5')
  if ($n -ne $t) {
    [IO.File]::WriteAllText($_.FullName, $n, $utf8)
    "geändert: $($_.FullName)"
  }
}
