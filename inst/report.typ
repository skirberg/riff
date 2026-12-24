// The page design. R fills report.json and this draws it.
#let d = json("report.json")
#let ink = rgb(d.color.ink)
#let paint = rgb(d.color.paint)
#let quiet = rgb(d.color.quiet)
#let soft = color.mix((ink, 62%), (white, 38%))
#let hair = color.mix((ink, 16%), (white, 84%))
#let side = 0.7in
#let rail = 1.6in

#let run(pieces) = for p in pieces {
  if p.style == "bold" { strong(p.text) } else if p.style == "italic" { emph(p.text) } else { p.text }
}
#let body(paras) = pad(left: rail, for p in paras { par(run(p)) })
#let display(size, it, ..more) = text(font: "Riff Display", size: size, tracking: -0.022em, ..more, it)
#let mark(height, fill) = image(
  bytes(read("mark.svg").replace("#1D1233", fill.to-hex())), format: "svg", height: height, alt: "Riff")

// Set a heading in lines of similar length, with the same number of lines
#let even(it, wide) = context {
  let limit = wide.to-absolute()
  let tall = measure(block(width: limit, it)).height
  let (low, high) = (limit * 0.4, limit)
  for _ in range(9) {
    let middle = (low + high) / 2
    if measure(block(width: middle, it)).height > tall { low = middle } else { high = middle }
  }
  block(width: high, it)
}

#set document(title: d.about.title, author: if d.about.author == none { () } else { d.about.author })
#set text(font: "Riff Text", size: 11pt, fill: ink, lang: "en", number-type: "lining")
#set par(leading: 0.62em, spacing: 1.35em)
#show heading: set text(font: "Riff Display", weight: "regular", tracking: -0.022em)
#show heading: set par(leading: 0.42em)
#show heading: set block(above: 0pt, below: 0pt)

#set page(
  paper: d.about.paper, margin: (x: side, top: 0.8in, bottom: 0.95in),
  footer-descent: 0.38in,
  footer: context {
    set text(font: "Riff Sans", size: 7.5pt, fill: soft)
    grid(columns: (rail, 1fr), text(fill: ink, weight: "bold", counter(page).display()), d.about.title)
  },
)

// Cover: every bar grows from the left edge of the page
#page(margin: 0pt, fill: paint, footer: none, layout(area => {
  let bars = d.cover
  let tallest = calc.max(1, ..bars.map(b => if b.value == none { 0 } else { b.value }))
  // The title is as big as the page allows
  let wide = area.width - 2 * side
  let set-title(size) = { set par(leading: 0.2em); display(size, d.about.title, top-edge: "cap-height", bottom-edge: "baseline", hyphenate: false) }
  let size = 132pt
  while size > 30pt and (measure(block(width: wide, set-title(size))).height > 2.75in
    or d.about.title.split(" ").any(w => measure(display(size, w)).width > wide)) { size -= 2pt }
  let words = block(width: wide, {
    // Large letters carry empty space on the left, so pull them back to the margin
    move(dx: -0.07em * (size / 11pt), block(set-title(size)))
    if d.about.subtitle != none {
      set par(leading: 0.5em)
      v(calc.max(size * 0.36, 0.24in), weak: true)
      even(text(font: "Riff Sans", size: 15pt, d.about.subtitle), 5.6in)
    }
    v(0.26in, weak: true)
    text(font: "Riff Sans", size: 9.5pt, weight: "bold", (d.about.author, d.about.date).filter(x => x != none).join("  /  "))
  })
  place(top + left, dx: side, dy: 0.8in, words)
  if d.about.cover_note != none {
    place(top + left, dx: side, dy: area.height - 0.48in, text(font: "Riff Sans", size: 8pt, d.about.cover_note))
  }
  let start = calc.max(area.height * 0.44, 0.8in + measure(words).height + 0.4in)
  let step = if bars.len() > 0 { (area.height - 0.72in - start) / bars.len() } else { 0pt }
  let label = calc.min(11pt, step * 0.62)
  for (i, b) in bars.enumerate() {
    if b.value == none { continue }
    let last = i == bars.len() - 1
    let wide = b.value / tallest * (area.width - 1.35in)
    place(top + left, dy: start + step * i, rect(width: wide, height: step * 0.8, fill: if last { white } else { ink }))
    if last or i == 0 {
      let roomy = wide > side + 0.5in
      let said = if roomy or b.label == "" { b.number } else { b.label + "   " + b.number }
      place(top + left, dx: wide + 7pt, dy: start + step * i,
        box(height: step * 0.8, align(horizon, text(font: "Riff Sans", weight: "bold", size: label, said))))
      if roomy and b.label != "" {
        place(top + left, dx: side, dy: start + step * i, box(height: step * 0.8, align(horizon,
          text(font: "Riff Sans", weight: "bold", size: label, fill: if last { ink } else { white }, b.label))))
      }
    }
  }
}))

#let glance(b) = context {
  pagebreak(weak: true)
  heading(level: 1, text(30pt, b.title))
  v(0.5in)
  // The rows share the page, however many there are
  let size = if b.rows.len() <= 4 { 84pt } else { 60pt }
  let widest = calc.max(..b.rows.map(r => measure(display(size, r.number)).width))
  let fit = calc.min(1, 3.4in / widest)
  for r in b.rows {
    line(length: 100%, stroke: 0.8pt + ink)
    v(15pt, weak: true)
    grid(columns: (calc.min(widest, 3.4in) + 0.35in, 1fr),
      display(size * fit, r.number, top-edge: "cap-height"),
      { set par(leading: 0.55em); text(16pt, top-edge: "cap-height", run(r.text)) })
    v(1fr)
  }
}

#let chapters = counter("chapter")
#let chapter(b) = {
  pagebreak(weak: true)
  // A band that runs off the top and sides of the page
  block(width: 100%, height: 2.35in, below: 0.38in, {
    place(top + left, dx: -side, dy: -0.8in, rect(width: 100% + 2 * side, height: 3.15in, fill: paint))
    // One bar for chapter one, two for chapter two
    chapters.step()
    context {
      let count = chapters.get().first()
      let step = calc.min(0.2in, 1in / count)
      for i in range(count) {
        place(top + left, dx: -side, dy: -0.3in + i * step, rect(width: side + rail * (1 - 0.16 * calc.rem(i, 5)) - 0.28in, height: step * 0.65, fill: ink))
      }
      // Long titles get smaller, so they never reach the bars
      let title(size) = heading(level: 1, text(size, b.title))
      let size = 38pt
      while size > 14pt and measure(block(width: 6.8in, title(size))).height > 2.15in - count * step { size -= 1pt }
      place(bottom + left, dy: -0.32in, even(title(size), 6.8in))
    }
  })
  if b.text != none { body(b.text) }
}

#let exhibit(b) = block(width: 100%, breakable: false, above: 0.34in, below: 0.34in, {
  set text(font: "Riff Sans", size: 8pt)
  set par(leading: 0.5em, spacing: 0.6em)
  line(length: 100%, stroke: 0.8pt + ink)
  v(9pt, weak: true)
  grid(columns: (rail, 1fr),
    text(weight: "bold", size: 9pt)[Exhibit #b.count],
    {
      even(heading(level: 2, text(15pt, b.title)), 5.5in)
      if b.unit != none { v(6pt, weak: true); text(9pt, fill: soft, b.unit) }
    })
  v(13pt, weak: true)
  image(b.svg, width: 100%, alt: b.title + if b.unit != none { ". " + b.unit } else { "" })
  v(9pt, weak: true)
  set text(7.5pt, fill: soft)
  if b.note != none { par("Note: " + b.note) }
  if b.source != none { par("Source: " + b.source) }
})

#let shout(b) = block(above: 0.42in, below: 0.42in, breakable: false, width: 100%, {
  place(left + top, dx: -side, rect(width: side + rail - 0.28in, height: 0.2in, fill: ink))
  pad(left: rail, { set par(leading: 0.4em); even(display(23pt, b.text, top-edge: "cap-height"), 5.5in) })
})

#let sources(b) = block(width: 100%, breakable: false, above: 0.42in, {
  line(length: 100%, stroke: 0.8pt + ink)
  v(12pt, weak: true)
  set text(font: "Riff Sans", size: 8.5pt)
  set par(leading: 0.55em, spacing: 1em)
  grid(columns: (rail, 1fr), heading(level: 2, text(12pt, b.title)), for p in b.text { par(run(p)) })
})

#counter(page).update(2)
#for b in d.blocks {
  if b.kind == "glance" { glance(b) }
  else if b.kind == "chapter" { chapter(b) }
  else if b.kind == "say" { body(b.text) }
  else if b.kind == "shout" { shout(b) }
  else if b.kind == "exhibit" { exhibit(b) }
  else if b.kind == "sources" { sources(b) }
}
#if d.blocks.len() > 0 {
  v(1fr)
  grid(columns: (rail, 1fr), mark(10pt, ink), text(font: "Riff Sans", size: 7.5pt, fill: soft)[Made with Riff, an open R package by Sami Kirberg.])
}
