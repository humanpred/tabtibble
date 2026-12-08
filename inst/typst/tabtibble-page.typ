#let tabtibble-page-side(margin, name, width, height) = {
  if type(margin) == dictionary {
    let other = if name == "left" { "inside" } else if name == "right" { "outside" } else { none }
    margin = margin.at(name, default: if other == none { auto } else { margin.at(other, default: auto) })
  }
  if margin == auto {
    let known = (width, height).filter(side => side != auto)
    margin = if known.len() == 0 { 0pt } else { 2.5 / 21 * calc.min(..known) }
  }
  let margin = 0% + margin
  let of = if name in ("left", "right") { width } else { height }
  margin.ratio * (if of == auto { 0pt } else { of }) + margin.length.to-absolute()
}
// The text area (of one page column) of the page as it is set (flip: false)
// or turned (flip: true). A side of automatic size is `none`: the page grows
// with its content that way, so nothing is too wide (width) or too tall
// (height) for it.
#let tabtibble-page-area(flip) = {
  let flipped = page.flipped != flip
  let (width, height) = if flipped { (page.height, page.width) } else { (page.width, page.height) }
  let w = if width == auto { none } else {
    width - tabtibble-page-side(page.margin, "left", width, height) - tabtibble-page-side(page.margin, "right", width, height)
  }
  let h = if height == auto { none } else {
    height - tabtibble-page-side(page.margin, "top", width, height) - tabtibble-page-side(page.margin, "bottom", width, height)
  }
  let n = page.columns
  if n > 1 and w != none {
    let gutter = 0% + columns.gutter
    w = (w - (n - 1) * (gutter.ratio * w + gutter.length.to-absolute())) / n
  }
  (width: w, height: h, landscape: width != auto and height != auto and width > height)
}
// A cell's own settings that do not change its size: a cell with only these
// is measured as its body.
#let tabtibble-page-styling = ("body", "fill", "stroke", "align", "breakable")
// The cells of a table by column. A cell with settings of its own that can
// change its size (an inset, say) but that stays in one column and one row
// is read as its body, which is no wider than the cell can be with its own
// inset of zero: the table is then not `exact`, and what is worked out from
// it is a lower bound of its widths. A cell that spans columns (other than
// a heading line) or rows leaves the columns of the others unknown: `none`.
#let tabtibble-page-cells(whole) = {
  let count = if type(whole.columns) == int { whole.columns } else { whole.columns.len() }
  let head = ()
  let heads = range(count).map(column => ())
  let columns = range(count).map(column => ())
  let lines = ()
  let column = 0
  let exact = true
  let plain(cell) = cell.func() != table.cell or cell.fields().keys().all(field => field in tabtibble-page-styling)
  let single(cell) = cell.at("colspan", default: 1) == 1 and cell.at("rowspan", default: 1) == 1
  let body(cell) = if cell.func() == table.cell { cell.body } else { cell }
  for child in whole.children {
    let header = child.func() == table.header
    if header and child.at("level", default: 1) == 1 {
      head.push(child)
      let k = 0
      for cell in child.children {
        if cell.func() in (table.hline, table.vline) { continue }
        if not single(cell) { return none }
        if not plain(cell) { exact = false }
        heads.at(calc.rem(k, count)).push(body(cell))
        k += 1
      }
      continue
    }
    for cell in if header { child.children } else { (child,) } {
      if cell.func() in (table.hline, table.vline) { continue }
      if plain(cell) or (single(cell) and not header) {
        if not plain(cell) { exact = false }
        columns.at(column).push(body(cell))
        column = calc.rem(column + 1, count)
      } else if (cell.at("colspan", default: 1) == count and cell.fields().keys().all(field => field in ("body", "colspan", "align"))) {
        lines.push(cell.body)
      } else {
        return none
      }
    }
  }
  (head: head, heads: heads, columns: columns, lines: lines, count: count, exact: exact)
}
#let tabtibble-page-tallest(width, bodies) = calc.max(0pt, ..bodies.map(body => measure(width: width, body).height))
#let tabtibble-page-unhyphenated(values) = values.map(value => {
  set text(hyphenate: false)
  value
})
// The width of the longest of some words as a cell of a table's body shows
// them: the same definition as a table with topic columns has for its own
// check (`tabtibble-topic-word-width`), which a member with topic columns
// gives as its `word-width`; this one is a plain table's.
#let tabtibble-page-word-width(words) = measure(table(
  columns: 1, inset: 0pt, table.header(table.cell(inset: 0pt)[]), table.cell(inset: 0pt, stack(..words)),
)).width
// The words of a form's columns, as a column's cells have them (topic values
// and data values), and the words of its column header.
#let tabtibble-page-words(m, form, column) = {
  let topics = m.topics - form
  if column < topics { m.topic-words.at(form + column) } else { m.data-words.at(column - topics) }
}
#let tabtibble-page-head-words(m, form, column) = m.head-words.at(form + column)
// The words of a form's heading lines: of the values of the topic columns
// in the line.
#let tabtibble-page-line-words(m, form) = range(form).map(level => m.line-words.at(level)).flatten()
#let tabtibble-page-insets() = {
  let inset = table.inset
  let get(key, fallback) = {
    if type(inset) != dictionary { return inset }
    inset.at(key, default: inset.at(fallback, default: inset.at("rest", default: none)))
  }
  let sides = (get("left", "x"), get("right", "x"), get("top", "y"), get("bottom", "y"))
  if sides.any(side => side == none or type(side) not in (length, relative) or (0% + side).ratio != 0%) { return none }
  let (l, r, t, b) = sides.map(side => (0% + side).length.to-absolute())
  (x: l + r, y: t + b)
}
// The width of a content in the column header's row of a table of `count`
// columns, in column `column`, without the cell's insets: measured there, so
// that a rule of the document for that row (or column) applies to it.
#let tabtibble-page-in-header(count, column, body, insets) = {
  let row = range(count).map(k => if k == column { body } else { [] })
  measure(table(columns: count, column-gutter: 0pt, table.header(..row))).width - count * insets.x
}
// A form fits an area when no column is narrower than the longest word of
// its values or of its header, no heading line is narrower than the longest
// word in it, and no topic value, under the column header and the tallest
// heading line, is taller than the area: measured on a probe of the form's
// cells (as tabtibble's "auto" layout measures one). A form with cells read
// as their bodies (not `exact`) is checked on those, which is what can be
// known of it: a table too wide even so does not fit. A form whose cells
// cannot be placed in their columns fits where it has no topic column left
// as a column, as tabtibble's "auto" layout takes such a table; nothing else
// of it can be checked.
#let tabtibble-page-probe-fits(m, form, area) = {
  let whole = (m.whole)(form)
  let cells = tabtibble-page-cells(whole)
  let topics = m.topics - form
  if cells == none { return topics == 0 }
  let count = cells.count
  let insets = tabtibble-page-insets()
  let head-words = range(count).map(column => {
    let words = tabtibble-page-head-words(m, form, column)
    if insets == none { measure(stack(..words)).width } else { tabtibble-page-in-header(count, column, stack(..words), insets) }
  })
  let word-widths = range(count).map(column => (m.word-width)(tabtibble-page-words(m, form, column)))
  let line-words = tabtibble-page-line-words(m, form)
  let probe = table(
    columns: whole.columns,
    ..cells.head,
    ..if cells.lines.len() > 0 {
      (table.cell(colspan: count, stack(
        block(height: 0pt, stack(..cells.lines)),
        layout(size => {
          if measure(stack(..line-words)).width > size.width + 0.01pt { block(height: 1000000000pt) } else {
            block(height: tabtibble-page-tallest(size.width, cells.lines))
          }
        }),
      )),)
    },
    ..range(count).map(column => stack(
      block(height: 0pt, stack(..cells.columns.at(column))),
      layout(size => {
        let needed = calc.max(word-widths.at(column), head-words.at(column))
        if needed > size.width + 0.01pt {
          block(height: 1000000000pt)
        } else if column < topics {
          block(height: tabtibble-page-tallest(size.width, tabtibble-page-unhyphenated(m.topic-values.at(form + column))))
        }
      }),
    )),
  )
  let tall = if area.width == none { measure(probe).height } else { measure(width: area.width, probe).height }
  if area.height == none { tall < 100000000pt } else { tall <= area.height + 0.01pt }
}
// The widths Typst gives automatic columns in an available width: each
// column as wide as its widest cell, and where they are wider than the
// width together, every column wider than a fair share cut to that share.
// Without a width (a page of automatic width), each column its own.
#let tabtibble-page-resolve(natural, available) = {
  if available == none { return natural }
  let natural = natural.map(w => calc.min(w, available))
  let fair = -1000000pt
  let last = fair
  let redistribute = available
  let overlarge = natural.len()
  let changed = true
  while changed and overlarge > 0 {
    changed = false
    last = fair
    fair = redistribute / overlarge
    for w in natural {
      if w <= fair and w > last {
        redistribute -= w
        overlarge -= 1
        changed = true
      }
    }
  }
  natural.map(w => if w > fair { fair } else { w })
}
// What a form of a member is made of, measured once for every area: its
// cells, each column's width without bounds and the width of its longest
// word (both with the cells' insets; the column header's measured in the
// header's row). `staged` when the column widths can be worked out here as
// Typst works them out, which the decision then uses instead of measuring
// the whole table.
#let tabtibble-page-prep(m, form) = {
  let whole = (m.whole)(form)
  let cells = tabtibble-page-cells(whole)
  let insets = tabtibble-page-insets()
  let readable = (
    cells != none and cells.exact and insets != none
      and (type(whole.columns) == int or whole.columns.all(column => column == auto))
      and table.column-gutter in (auto, 0pt, (), none)
  )
  if not readable { return (whole: whole, readable: false, staged: false) }
  let count = cells.count
  let body = range(count).map(j => measure(stack(..cells.columns.at(j))))
  let natural = range(count).map(j => {
    calc.max(body.at(j).width, tabtibble-page-in-header(count, j, stack(..cells.heads.at(j)), insets)) + insets.x
  })
  let words = range(count).map(j => calc.max(
    (m.word-width)(tabtibble-page-words(m, form, j)),
    tabtibble-page-in-header(count, j, stack(..tabtibble-page-head-words(m, form, j)), insets),
  ) + insets.x)
  // A column whose every filled cell is one line: its stack is as tall as
  // its filled cells' lines (a filled cell is at least one line tall).
  let line = measure([x]).height
  let filled = cells.columns.map(column => column.map(cell => cell != []))
  let single = range(count).map(j => body.at(j).height <= filled.at(j).filter(f => f).len() * line + 0.01pt)
  (
    whole: whole, readable: true, staged: cells.lines.len() == 0, cells: cells, count: count, insets: insets,
    natural: natural, words: words, line: line, filled: filled, single: single,
    rows: cells.columns.at(0).len(),
  )
}
#let tabtibble-page-fixed(p, widths) = table(
  columns: widths,
  ..p.cells.head,
  ..range(p.rows).map(i => range(p.count).map(j => p.cells.columns.at(j).at(i))).flatten(),
)
#let tabtibble-page-measure(width, body) = if width == none { measure(body) } else { measure(width: width, body) }
// The table's height at resolved widths. Where one column wraps and every
// other column's cells are one line, a row is as tall as its wrapping cell,
// or one line where that cell is empty and the row has another, plus the
// cells' insets: so only that column is laid out, as a stack. Otherwise the
// table, with its widths fixed.
#let tabtibble-page-height(p, widths, width) = {
  let wrapping = range(p.count).filter(j => widths.at(j) < p.natural.at(j) - 0.01pt)
  let rest = range(p.count).filter(j => j not in wrapping)
  if wrapping.len() != 1 or not rest.all(j => p.single.at(j)) {
    return tabtibble-page-measure(width, tabtibble-page-fixed(p, widths)).height
  }
  let header = tabtibble-page-measure(width, table(columns: widths, ..p.cells.head)).height
  let j = wrapping.first()
  let stacked = measure(width: widths.at(j) - p.insets.x, stack(..p.cells.columns.at(j))).height
  let lines = range(p.rows).filter(i => not p.filled.at(j).at(i) and rest.any(k => p.filled.at(k).at(i))).len()
  header + stacked + lines * p.line + p.rows * p.insets.y
}
// A form of a member in an area: whether it fits, whether any column is
// narrower than its widest cell (the table wraps), its column widths, and
// its height when asked for (or when it fits and wraps).
#let tabtibble-page-try(m, p, form, area, height: false) = {
  if not p.staged {
    let fits = tabtibble-page-probe-fits(m, form, area)
    return (
      fits: fits, wraps: true, widths: none,
      height: if fits or height { tabtibble-page-measure(area.width, p.whole).height },
    )
  }
  let widths = tabtibble-page-resolve(p.natural, area.width)
  let fits = range(p.count).all(j => p.words.at(j) <= widths.at(j) + 0.01pt)
  if fits and m.topics - form > 0 and area.height != none {
    let header = tabtibble-page-measure(area.width, table(columns: widths, ..p.cells.head)).height
    fits = range(m.topics - form).all(j => {
      let tallest = tabtibble-page-tallest(widths.at(j) - p.insets.x, tabtibble-page-unhyphenated(m.topic-values.at(form + j)))
      header + tallest + p.insets.y <= area.height + 0.01pt
    })
  }
  let wraps = range(p.count).any(j => widths.at(j) < p.natural.at(j) - 0.01pt)
  (fits: fits, wraps: wraps, widths: widths, height: if (fits and wraps) or height { tabtibble-page-height(p, widths, area.width) })
}
#let tabtibble-page-fits(m, form, area) = {
  let p = tabtibble-page-prep(m, form)
  if p.staged { tabtibble-page-try(m, p, form, area).fits } else { tabtibble-page-probe-fits(m, form, area) }
}
// Whether a form of a member, written in an area, has a column narrower than
// the longest word of its values or header, or a heading line narrower than
// its longest word; `none` where its cells cannot be read one by one.
#let tabtibble-page-overruns(m, form, area) = {
  let p = tabtibble-page-prep(m, form)
  if not p.readable { return none }
  let widths = tabtibble-page-resolve(p.natural, area.width)
  let line-words = tabtibble-page-line-words(m, form)
  let table-width = widths.sum(default: 0pt) - p.insets.x
  (
    range(p.count).any(j => p.words.at(j) > widths.at(j) + 0.01pt)
      or (line-words.len() > 0 and measure(stack(..line-words)).width > table-width + 0.01pt)
  )
}
// What the tables of a wrapper take together on a page of an area: each
// table's height in its first form at the area's width, as the decision
// measures it, and what the wrapper writes around the tables (their
// captions, the text after each, the space between them), measured with
// every table replaced by a block of no height: a block, as the table is,
// so that a figure keeps the gap between its body and its caption (an empty
// figure body drops it) and the blocks keep their spacing. Where the tables
// fall on a page does not enter.
#let tabtibble-page-together(members, area, body) = {
  let tables = members.map(m => {
    let p = tabtibble-page-prep(m, m.first)
    tabtibble-page-try(m, p, m.first, area, height: true).height
  }).sum(default: 0pt)
  let around = measure(width: area.width, {
    show <tabtibble-page-slot>: it => block(height: 0pt)
    body
  }).height
  tables + around
}
// The decision for the tables of one wrapper, once for all of them, from
// the page's settings and from measurement alone. `home` is the page as it
// is set where the wrapper is, `other` the page turned; a table goes on the
// other page only where that is wider, and a page of automatic size in
// either direction is never turned.
//
// "auto": 1. every member on the home page in its first form, fitting, and
// no more than `limit` times as tall as on the other page (a member that
// does not wrap passes, and so does every member where the page cannot be
// turned); where all fit but some member is taller than that, they still
// stay when together, with what the wrapper writes around them, they are
// no taller than the home page's text (`one-page`: a short table is not
// turned for wrapping, as turning puts it on pages of its own; measured
// only then); 2. the other page, first form, fitting; 3. the home page, the
// first later form every member fits; 4. the same on the other page; 5. the
// last resort: the wider page, every member in its last form, written so
// that nothing refuses it, what overruns overrunning.
// "portrait" or "landscape": the page of that orientation where it can be
// had (otherwise the home page), the first form every member fits there, or
// the last resort on that page.
#let tabtibble-page-decide(members, asked: "auto", limit: auto, body: []) = {
  let home = tabtibble-page-area(false)
  let other = tabtibble-page-area(true)
  let forms(k) = members.map(m => calc.min(m.first + k, m.last))
  let steps = calc.max(0, ..members.map(m => m.last - m.first))
  let all-fit(k, area) = members.zip(forms(k)).all(((m, form)) => tabtibble-page-fits(m, form, area))
  let result(step, flip, k, lenient: false) = (
    step: step, flip: flip, forms: if lenient { members.map(m => m.last) } else { forms(k) }, lenient: lenient, one-page: false,
  )
  let sized = home.width != none and home.height != none
  let can-flip = sized and other.width > home.width + 0.01pt
  if asked != "auto" {
    let flip = sized and other.landscape == (asked == "landscape") and other.landscape != home.landscape
    let area = if flip { other } else { home }
    let landscape = area.landscape
    for k in range(steps + 1) {
      if all-fit(k, area) {
        return (..result(if k == 0 { if flip { 2 } else { 1 } } else { if flip { 4 } else { 3 } }, flip, k), limit: none)
      }
    }
    return (..result(5, flip, 0, lenient: true), limit: none)
  }
  let limit = if limit == auto { if can-flip { home.height / other.height } else { 1 } } else { limit }
  let fit = true
  let over = false
  for m in members {
    let p = tabtibble-page-prep(m, m.first)
    let here = tabtibble-page-try(m, p, m.first, home)
    if not here.fits { fit = false; break }
    if not over and can-flip and here.wraps {
      let there = tabtibble-page-try(m, p, m.first, other, height: true)
      if here.height > limit * there.height + 0.01pt { over = true }
    }
  }
  if fit and not over { return (..result(1, false, 0), limit: limit) }
  if fit and tabtibble-page-together(members, home, body) <= home.height + 0.01pt {
    return (..result(1, false, 0), limit: limit, one-page: true)
  }
  if can-flip and all-fit(0, other) { return (..result(2, true, 0), limit: limit) }
  for k in range(1, steps + 1) {
    if all-fit(k, home) { return (..result(3, false, k), limit: limit) }
  }
  if can-flip {
    for k in range(1, steps + 1) {
      if all-fit(k, other) { return (..result(4, true, k), limit: limit) }
    }
  }
  (..result(5, can-flip, 0, lenient: true), limit: limit)
}
// What a wrapper decided, in one element of metadata that shows nothing
// (`<tabtibble-page>`): the layout asked for, the step taken, whether step 1
// was taken although a table was over the wrap limit because the tables
// fit one page (`one-page`), the orientation of the pages the tables are on
// ("auto" on a page of automatic size), and for each table its caption, its
// form and whether it overruns
// (which only the last resort allows; `none` where the table cannot be read
// cell by cell).
#let tabtibble-page-record(members, decision, asked) = {
  let area = tabtibble-page-area(decision.flip)
  (
    asked: asked,
    step: decision.step,
    one-page: decision.one-page,
    orientation: if area.width == none or area.height == none { "auto" } else if area.landscape { "landscape" } else { "portrait" },
    tables: members.zip(decision.forms).map(((m, form)) => {
      let cells = tabtibble-page-cells((m.whole)(form))
      (
        caption: m.caption,
        form: form,
        overruns: if cells == none or not cells.exact { none } else if decision.lenient {
          tabtibble-page-overruns(m, form, area)
        } else { false },
      )
    }),
  )
}
#let tabtibble-page(members, asked: "auto", limit: auto, body) = context {
  let decision = tabtibble-page-decide(members, asked: asked, limit: limit, body: body)
  [#metadata(tabtibble-page-record(members, decision, asked))<tabtibble-page>]
  show <tabtibble-page-slot>: it => (members.at(it.value).write)((
    form: decision.forms.at(it.value), lenient: decision.lenient,
  ))
  if decision.flip { page(flipped: true, body) } else { body }
}
