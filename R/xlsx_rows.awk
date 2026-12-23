# One line per spreadsheet row, columns A to H; text cells become #index (shared strings)
BEGIN { RS = "</row>"; OFS = "\t" }
{
  n = split($0, c, "<c r=\"")
  if (n < 2) next
  split("", o)
  for (i = 2; i <= n; i++) {
    p = index(c[i], "<v>"); if (!p) continue
    s = substr(c[i], p + 3); s = substr(s, 1, index(s, "</v>") - 1)
    o[substr(c[i], 1, 1)] = (index(c[i], "t=\"s\"") ? "#" : "") s
  }
  print o["A"], o["B"], o["C"], o["D"], o["E"], o["F"], o["G"], o["H"]
}
