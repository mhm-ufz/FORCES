// Doxygen emits a row for each specific procedure of a Fortran generic.
// Keep its detail anchors and group the entries in the HTML member overview.
document.addEventListener("DOMContentLoaded", () => {
  // Doxygen can omit summary links when a section consists entirely of named groups.
  const summaryLinks = document.querySelector(".header .summary");
  if (summaryLinks) {
    const links = [];
    for (const anchor of document.querySelectorAll(".memberdecls h2 > a:is(#pub-methods, #pub-attribs)")) {
      const href = `#${anchor.id}`;
      if (summaryLinks.querySelector(`a[href="${href}"]`)) continue;
      const link = document.createElement("a");
      link.href = href;
      link.textContent = anchor.parentElement.textContent.trim();
      links.push(link, " | ");
    }
    summaryLinks.prepend(...links);
  }

  for (const table of document.querySelectorAll(".contents table.memberdecls")) {
    const sections = [new Map()];
    for (const row of table.rows) {
      if (row.matches(".heading, .groupHeader, .inherit_header")) {
        sections.push(new Map());
      }
      const kind = row.querySelector(".memItemLeft")?.textContent.trim();
      const cell = row.querySelector(".memItemRight");
      const link = cell?.querySelector("a.el[href^='#']");
      if (!/^generic(?:\s*,|$)/i.test(kind) || !link || !row.id.startsWith("r_")) continue;

      const name = link.textContent;
      const description = row.nextElementSibling;
      const brief = description?.classList.contains(`memdesc:${row.id.slice(2)}`) ? description : null;
      const section = sections[sections.length - 1];
      if (!section.has(name)) section.set(name, []);
      section.get(name).push({ row, cell, link, brief });
    }

    for (const section of sections) {
      for (const overloads of section.values()) {
        if (overloads.length < 2) continue;
        const [first, ...rest] = overloads;
        const details = document.createElement("details");
        const summary = document.createElement("summary");
        summary.textContent = `${overloads.length} overloads`;
        const list = document.createElement("ul");
        const sharedBrief = first.brief?.querySelector(".mdescRight")?.textContent.trim();
        for (const overload of overloads) {
          const item = document.createElement("li");
          const target = overload.link.cloneNode(true);
          const signature = overload.cell.textContent.trim().slice(overload.link.textContent.length).trim();
          target.textContent = !signature || signature.startsWith("(") ? `${overload.link.textContent}${signature}` : signature;
          item.append(target);
          const brief = overload.brief?.querySelector(".mdescRight");
          if (brief && brief.textContent.trim() !== sharedBrief) {
            const description = document.createElement("div");
            for (const child of brief.childNodes) description.append(child.cloneNode(true));
            item.append(description);
          }
          list.append(item);
        }
        details.append(summary, list);
        first.cell.replaceChildren(first.link, details);
        for (const { row, brief } of rest) {
          row.hidden = true;
          if (brief) brief.hidden = true;
        }
      }
    }
  }
});
