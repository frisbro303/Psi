#let s = 824pt
#set page(width: 1024pt, height: 1024pt, margin: 100pt, fill: none)
#box(width: s, height: s, radius: s * 0.2267,
  fill: gradient.linear(rgb("#f7f1e3"), rgb("#ece3cf"), angle: 90deg),
  stroke: (s / 300) + rgb("#d9cfb8"),
  align(center + horizon, move(dy: 4pt * (s / 150pt),
    text(font: "Times New Roman", fallback: false, size: s * 0.72, fill: rgb("#23201c"), top-edge: "bounds", bottom-edge: "bounds")[ψ])))
