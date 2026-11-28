(() => {
  const form = document.querySelector("#epcl-search");
  if (!form) return;

  const query = document.querySelector("#epcl-query");
  const status = document.querySelector("#epcl-search-status");
  const results = document.querySelector("#epcl-results");
  const indexUrl = new URL("search-index.json", document.currentScript.src);
  const normalize = (text) => text.normalize("NFD").replace(/\p{M}/gu, "").toLowerCase();
  const termsFrom = (text) => [...new Set(normalize(text).match(/[\p{L}\p{N}]+/gu) || [])];

  let indexPromise;
  let searchNumber = 0;

  function loadIndex() {
    if (!indexPromise) {
      indexPromise = fetch(indexUrl)
        .then((response) => {
          if (!response.ok) throw new Error("Index unavailable");
          return response.json();
        })
        .then(({ reports, pages }) => {
          const byId = new Map(reports.map((report) => [report.report_id, {
            ...report,
            heading: new Set(termsFrom([report.title, report.agency].join(" "))),
            metadata: new Set(termsFrom([
              report.title, report.agency, report.reporting_year, report.document_type,
              report.keywords, report.description, report.language
            ].join(" "))),
            pages: []
          }]));
          for (const page of pages) {
            byId.get(page.report_id)?.pages.push(page);
          }
          return [...byId.values()];
        })
        .catch((error) => {
          indexPromise = undefined;
          throw error;
        });
    }
    return indexPromise;
  }

  function findReports(reports, terms) {
    const matches = [];
    for (const report of reports) {
      const missing = terms.filter((term) => !report.metadata.has(term));
      const headingScore = terms.filter((term) => report.heading.has(term)).length;
      const metadataScore = (terms.length - missing.length) * 3 + headingScore * 6;
      let bestPage;
      let bestScore = 0;

      for (const page of report.pages) {
        const normalized = normalize(page.text);
        const words = new Set(normalized.match(/[\p{L}\p{N}]+/gu) || []);
        if (missing.some((term) => !words.has(term))) continue;
        const matched = terms.filter((term) => words.has(term));
        const phraseBonus = terms.length > 1 && normalized.includes(terms.join(" ")) ? 2 : 0;
        const score = matched.length + phraseBonus;
        if (score > bestScore) {
          bestPage = page;
          bestScore = score;
        }
      }

      if (!missing.length || bestPage) {
        matches.push({ report, page: bestPage, score: metadataScore + bestScore });
      }
    }
    return matches.sort((a, b) => b.score - a.score ||
      b.report.reporting_year.localeCompare(a.report.reporting_year) ||
      a.report.title.localeCompare(b.report.title));
  }

  function appendLink(parent, text, href) {
    const link = document.createElement("a");
    link.textContent = text;
    link.href = href;
    parent.append(link);
  }

  function renderMatch({ report, page }, terms) {
    const item = document.createElement("li");
    const title = document.createElement("strong");
    appendLink(title, report.title, new URL(report.pdf_url, indexUrl).href);
    item.append(title);
    const details = document.createElement("p");
    details.textContent = [report.agency, report.reporting_year, report.document_type]
      .filter(Boolean).join(" · ");
    item.append(details);

    if (page) {
      const words = page.text.split(" ");
      const first = words.findIndex((word) => termsFrom(word).some((term) => terms.includes(term)));
      const start = Math.max(0, first - 8);
      const end = start + 32;
      const excerpt = document.createElement("p");
      excerpt.textContent = (start ? "…" : "") + words.slice(start, end).join(" ") +
        (end < words.length ? "…" : "");
      item.append(excerpt);

      const url = new URL(report.pdf_url, indexUrl);
      url.hash = "page=" + page.pdf_page;
      appendLink(item, "Open PDF at page " + page.pdf_page, url.href);
    } else {
      appendLink(item, "Open PDF", new URL(report.pdf_url, indexUrl).href);
    }
    if (report.source_url) {
      item.append(" · ");
      appendLink(item, "Agency source", report.source_url);
    }
    return item;
  }

  form.addEventListener("submit", async (event) => {
    event.preventDefault();
    const currentSearch = ++searchNumber;
    results.replaceChildren();
    const terms = termsFrom(query.value);
    if (!terms.length) {
      status.textContent = "Enter a word or phrase to search.";
      return;
    }
    status.textContent = "Searching reports…";
    try {
      const reports = await loadIndex();
      if (currentSearch !== searchNumber) return;
      const matches = findReports(reports, terms);
      for (const match of matches.slice(0, 50)) results.append(renderMatch(match, terms));
      status.textContent = matches.length
        ? matches.length + (matches.length === 1 ? " report found." : " reports found.") +
          (matches.length > 50 ? " Showing the first 50. Refine your search for more specific results." : "")
        : "No reports matched. Try fewer words or browse by agency below.";
    } catch {
      if (currentSearch === searchNumber) {
        status.textContent = "Search is temporarily unavailable. You can still browse by agency below.";
      }
    }
  });
})();
