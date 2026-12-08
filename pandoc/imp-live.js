// Live updates for a Markdown buffer's impatient-mode page, which is the
// rendered document itself. `arthur/imp-live-page' (lisp/init-markdown.el) adds
// this to the page in a <script data-id="N">, N being the buffer's update state
// the page shows. It long-polls impatient-mode for updates and swaps in the new
// body, so MathJax, mermaid.js and the CSS stay loaded. If the stylesheets
// changed, it reloads the page instead.
{
  const name = location.pathname.split('/')[3];
  let shown = document.currentScript.dataset.id;
  // The stylesheets a document links to (`markdown-command's --css), as one
  // string. A body swap keeps the old ones, so when they change, reload.
  // MathJax adds <style> elements, not links, so they don't count.
  const sheets = d => Array.from(d.head.querySelectorAll('link[rel=stylesheet]'),
                                 l => l.getAttribute('href')).join('\n');
  const css = sheets(document);
  (async () => {
    while (true) {
      try {
        // impatient-mode answers once the buffer's state differs from SHOWN.
        const r = await fetch(`/imp/buffer/${name}?id=${shown}`, {cache: 'no-store'});
        if (!r.ok) throw new Error(r.status);
        shown = r.headers.get('X-Imp-Count');
        const doc = new DOMParser().parseFromString(await r.text(), 'text/html');
        if (sheets(doc) !== css) { location.reload(); return; }
        document.title = doc.title;
        document.body.innerHTML = doc.body.innerHTML;
        window.MathJax?.typesetPromise?.();
        // Draw the new body's mermaid diagrams (see pandoc/mermaid.lua).
        if (document.querySelector('pre.mermaid')) {
          if (window.drawMermaid) drawMermaid();
          // The page loaded without mermaid.js, before the first diagram was
          // added, and a body swap does not run the new head: reload.
          else if (!document.querySelector('script[data-mermaid]')) location.reload();
        }
      } catch {
        await new Promise(resolve => setTimeout(resolve, 2000));
      }
    }
  })();
}
