-- Pandoc Lua filter: render ```mermaid code blocks in HTML output with
-- mermaid.js. Each block becomes <pre class="mermaid">, which mermaid.js
-- replaces with an SVG in the browser, and the script is added to the page
-- header only in documents that contain a diagram. Other output formats keep
-- the block as plain code.
--
-- Pandoc's own HTML for such a block, <pre class="mermaid"><code>, is not
-- usable as is: mermaid parses the element's HTML, <code> tag included.

local URL = "https://cdn.jsdelivr.net/npm/mermaid@12.4.1/dist/mermaid.esm.min.mjs"
local found = false

-- Mermaid decodes entities in the element's HTML before parsing, so escaping
-- keeps "<-->" arrows, "<br>" in labels and a stray "</pre>" as diagram text.
local function escape(s)
  return (s:gsub("&", "&amp;"):gsub("<", "&lt;"):gsub(">", "&gt;"))
end

local blocks = {
  CodeBlock = function(el)
    if el.classes:includes("mermaid") and FORMAT:match("html") then
      found = true
      return pandoc.RawBlock("html",
        '<pre class="mermaid">' .. escape(el.text) .. "</pre>")
    end
  end,
}

-- A separate pass, so that every block has been seen before deciding.
-- data-mermaid lets the Emacs live preview tell whether the page loaded it.
local header = {
  Pandoc = function(doc)
    if not found then return nil end
    -- Mermaid would scale each diagram to the width of the text column
    -- (useMaxWidth), shrinking the text of a wide one well below the body
    -- text. Instead, draw diagrams at their natural size, with labels as large
    -- as the body text. On screen, a diagram may extend past the text column
    -- to the window width, centred on the column. Only one wider than that is
    -- scaled down to fit. In print, the limit is the column, so the page.
    -- The 1.25rem gutter matches LaTeX.css's body padding. It also absorbs
    -- the scrollbar, which 100vw includes, so the page does not scroll
    -- sideways.
    -- Diagrams are drawn on the page background, not in a code block's box.
    local script = pandoc.RawBlock("html", ([[
<style>
pre.mermaid { background: none; padding: 0; }
@media screen {
  pre.mermaid { width: calc(100vw - 2.5rem); max-width: none;
                margin-left: calc(50%% - 50vw + 1.25rem); }
}
pre.mermaid svg { display: block; margin: 0 auto; max-width: 100%%; height: auto; }
/* Browsers clip an HTML label at its box. Curly quotes (see smarten below) can
   make a label a pixel or two wider than mermaid measured: show it whole. */
pre.mermaid foreignObject { overflow: visible; }
</style>
<script type="module" data-mermaid>
import mermaid from '%s';
// Lay diagrams out with text in the body text's font and size. Module scripts
// run after the style sheets linked before them have loaded, so these are
// final.
const body = getComputedStyle(document.body);
const size = body.fontSize, font = body.fontFamily;
const px = parseFloat(size);
const config = {
  startOnLoad: false,
  // Sequence diagrams take their text font and sizes from these.
  fontFamily: font, fontSize: px,
  // Used by most other diagram types; pie charts have their own sizes.
  themeVariables: {fontFamily: font, fontSize: size, pieSectionTextSize: size,
                   pieLegendTextSize: size, pieTitleTextSize: 1.5 * px + 'px'},
  // Added after each diagram's own style sheet, so mermaid measures labels
  // with it. The ER, class, state and requirement style sheets fix edge
  // labels at 14px. Mermaid sets HTML labels' line spacing to 1.5 inline;
  // use pdflatex's instead (12pt lines for 10pt text), which it also keeps
  // in figures when a document widens the body's line spacing with setspace.
  themeCSS: `.edgeLabel .label { font-size: ${size}; }
             foreignObject div { line-height: 1.2 !important; }`,
};
for (const type of ['flowchart', 'sequence', 'gantt', 'journey', 'timeline',
                    'class', 'state', 'er', 'pie', 'quadrantChart', 'xyChart',
                    'requirement', 'mindmap', 'gitGraph', 'c4', 'sankey',
                    'packet', 'block', 'architecture', 'kanban', 'radar'])
  config[type] = {useMaxWidth: false};
// Types that set their own text fonts and sizes.
Object.assign(config.journey, {taskFontSize: px, taskFontFamily: font,
                               titleFontFamily: font});
Object.assign(config.er, {fontSize: px});
Object.assign(config.gantt, {fontSize: px, sectionFontSize: px});
mermaid.initialize(config);
// Mermaid sizes each label's box from the text as it measures it while
// drawing. Wait for the body's web font (LaTeX.css's Latin Modern, which shows
// a fallback font until it arrives), or labels would be measured in the
// fallback and no longer fit their boxes once it is swapped in. Asking for
// the styles also makes the browser fetch them. A font that fails to load
// leaves the fallback, as in the body text.
await Promise.allSettled(['', 'bold ', 'italic '].map(
  style => document.fonts.load(style + size + ' ' + font)));

// Pandoc's smart punctuation, as in the body text: --- and -- become dashes,
// ... an ellipsis, and straight quotes curly ones. It cannot be applied to
// the diagram source, where -- and quotes are also mermaid syntax, so it is
// applied to the drawn text of each label. A quote opens a quotation at the
// start of a label or after a space, opening bracket, dash or opening quote;
// otherwise it closes one or is an apostrophe. Math and code are left alone.
const opensQuote = /[\s([{–—‘“]/;
function smartenLabel(label) {
  const texts = document.createTreeWalker(label, NodeFilter.SHOW_TEXT, {
    acceptNode: node => node.parentElement.closest('math, code')
      ? NodeFilter.FILTER_REJECT : NodeFilter.FILTER_ACCEPT,
  });
  const nodes = [];
  for (let node; (node = texts.nextNode());) nodes.push(node);
  const before = nodes.map(node => node.data);
  // Mermaid sized the label for the straight punctuation, and curly quotes can
  // be a little wider. In an HTML label that wraps, they could push a word
  // onto an extra line, which would spill out of the label's box: keep that
  // label as it was. (A label a pixel or two wider shows past its box; see
  // the foreignObject rule above.)
  const html = label.localName === 'foreignObject' && label.firstElementChild;
  const height = html && html.scrollHeight;
  let previous = ' ';
  for (const node of nodes) {
    let out = '';
    for (const c of node.data.replace(/---/g, '—').replace(/--/g, '–')
                             .replace(/\.\.\./g, '…')) {
      if (c === '"') out += opensQuote.test(previous) ? '“' : '”';
      else if (c === "'") out += opensQuote.test(previous) ? '‘' : '’';
      else out += c;
      previous = c;
    }
    node.data = out;
  }
  if (html && html.scrollHeight > height)
    nodes.forEach((node, i) => { node.data = before[i]; });
}
function smarten(id) {
  const svg = document.getElementById(id);
  if (svg) svg.querySelectorAll('foreignObject, text').forEach(smartenLabel);
}

// Draws every diagram on the page not drawn yet. suppressErrors: a diagram is
// often invalid halfway through typing, and mermaid draws an error in its place.
// The Emacs live preview calls this after each update; it is set only now, so
// that the preview cannot draw diagrams before the font has loaded.
window.drawMermaid = () => mermaid.run(
  {querySelector: 'pre.mermaid', suppressErrors: true, postRenderCallback: smarten});
drawMermaid();
</script>]]):format(URL))
    -- Append to header-includes, keeping any set in the document's YAML.
    local hi = doc.meta["header-includes"]
    if hi == nil then
      hi = pandoc.MetaList{}
    elseif pandoc.utils.type(hi) ~= "List" then
      hi = pandoc.MetaList{hi}
    end
    hi:insert(pandoc.MetaBlocks{script})
    doc.meta["header-includes"] = hi
    return doc
  end,
}

return {blocks, header}
