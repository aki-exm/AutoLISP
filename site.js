(() => {
  const TOOLS = [
    {
      id: "tool-menu",
      name: "TOOL_MENU（一括ランチャー）",
      command: "TOOL",
      category: "ランチャー",
      featured: true,
      desc: "全ツールの案内・一括実行ランチャーメニュー。コマンド名を覚えていなくても画面から選んで実行できます。",
      manual: "./README.md",
      files: ["TOOL_MENU.lsp", "TOOL_MENU.dcl", "TOOL_MENU.ps1"],
      note: "※3ファイルを同じフォルダに保存して TOOL_MENU.lsp をロードしてください。",
    },
    {
      id: "route",
      name: "ROUTE（道路境界・車両軌跡）",
      command: "ROUTE",
      category: "車両・道路",
      desc: "道路境界に沿って内輪差を考慮した安全な車両軌跡を作図します。",
      manual: "./manuals/ROUTE_MANUAL.md",
      files: ["ROUTE.lsp", "VEHICLE_DATA.csv"],
      note: "※VEHICLE_DATA.csv を同じフォルダに保存すると車両データを読み込めます。",
    },
    {
      id: "track",
      name: "TRACK（JASO旋回軌跡図・諸元表）",
      command: "TRACK",
      category: "車両・道路",
      desc: "JASO規格準拠の自動車旋回軌跡図・4大軌跡線・諸元表を自動作図します。",
      manual: "./manuals/TRACK_MANUAL.md",
      files: ["TRACK.lsp", "VEHICLE_DATA.csv"],
      note: "※VEHICLE_DATA.csv を同じフォルダに保存してください。",
    },
    {
      id: "cont-offset",
      name: "CONT-OFFSET（連続オフセット）",
      command: "COFF / MOFF / ROFF",
      category: "階段・作図",
      desc: "逐次オフセット（COFF）・基準線オフセット（MOFF）・繰返しオフセット（ROFF）を直感的に実行します。",
      manual: "./manuals/CONT-OFFSET_MANUAL.md",
      files: ["CONT-OFFSET.lsp"],
    },
    {
      id: "stair-ui",
      name: "STAIR_UI（階段作図・画面入力版）",
      command: "STAIRUI",
      category: "階段・作図",
      desc: "ダイアログ画面で蹴上げ・踏面・段数を入力して階段断面を作図します（m単位対応）。",
      manual: "./manuals/STAIR_MANUAL.md",
      files: ["STAIR_UI.lsp", "STAIR_UI.dcl"],
      note: "※STAIR_UI.lsp と STAIR_UI.dcl を同じフォルダに保存してください。",
    },
    {
      id: "stair",
      name: "STAIR（階段断面・マウス指示版）",
      command: "STAIR",
      category: "階段・作図",
      desc: "コマンドライン入力とマウス方向指示で階段断面図（ささら桁）を描画します（m単位対応）。",
      manual: "./manuals/STAIR_MANUAL.md",
      files: ["STAIR.lsp"],
    },
    {
      id: "pointzoom",
      name: "PointZoom（頂点連続ズーム確認）",
      command: "PZ",
      category: "ポリライン・座標",
      desc: "ポリラインの各頂点を順番に拡大表示し、×マークで位置を確認します。",
      manual: "./manuals/PointZoom_MANUAL.md",
      files: ["PointZoom.lsp"],
    },
    {
      id: "plpt",
      name: "PLPT（頂点点・連番ラベル作成）",
      command: "PLPT",
      category: "ポリライン・座標",
      desc: "ポリラインの全頂点に点オブジェクトと接頭辞付き連番ラベルを自動配置します。",
      manual: "./manuals/PLPT_MANUAL.md",
      files: ["PLPT.lsp"],
    },
    {
      id: "plcsv",
      name: "PLCSV（頂点座標CSV出力）",
      command: "PLCSV",
      category: "ポリライン・座標",
      desc: "ポリラインの頂点座標をCSVファイルへ書き出します（平面直角座標系・3D対応）。",
      manual: "./manuals/PLCSV_MANUAL.md",
      files: ["PLCSV.lsp"],
    },
    {
      id: "csvpt",
      name: "CSVPT（座標CSVから点を作成）",
      command: "CSVPT",
      category: "ポリライン・座標",
      desc: "PLCSVの逆処理。座標CSV（点名,X,Y,Z）を読み込み、測量座標変換で点(POINT)を一括作成します（任意の点名ラベル・自動ズーム対応）。",
      manual: "./manuals/CSVPT_MANUAL.md",
      files: ["CSVPT.lsp"],
    },
    {
      id: "turn",
      name: "TURN（文字角度合わせ）",
      command: "TURN",
      category: "図形編集",
      desc: "テキスト（TEXT/MTEXT）の角度を選択した線分・ポリラインの傾きに揃えます（逆さ防止付き）。",
      manual: "./manuals/TURN_MANUAL.md",
      files: ["TURN.lsp"],
    },
    {
      id: "sclfix",
      name: "SCLFIX（面積・長さ基準の一括拡縮）",
      command: "SCLFIX",
      category: "図形編集",
      desc: "選択図形の面積値や長さを目標値に合わせる倍率を自動計算し、一括拡縮します。",
      manual: "./manuals/SCLFIX_MANUAL.md",
      files: ["SCLFIX.lsp"],
    },
  ];

  const CATEGORIES = ["すべて", "ランチャー", "車両・道路", "階段・作図", "ポリライン・座標", "図形編集"];

  const toolListEl = document.getElementById("tool-list");
  const toolCountEl = document.getElementById("tool-count");
  const searchInput = document.getElementById("tool-search");
  const filterContainer = document.getElementById("category-filters");
  const emptyStateEl = document.getElementById("empty-state");
  const openChangelogBtn = document.getElementById("open-changelog-btn");

  const modalEl = document.getElementById("manual-modal");
  const modalCmdEl = document.getElementById("modal-cmd");
  const modalTitleEl = document.getElementById("modal-title");
  const modalBodyEl = document.getElementById("modal-body");
  const modalFooterEl = document.getElementById("modal-footer");
  const modalCloseBtn = document.getElementById("modal-close-btn");

  let activeCategory = "すべて";
  let searchQuery = "";
  let lastFocusedEl = null;
  let activeRequestId = 0;
  const manualCache = new Map();

  function escapeHtml(str) {
    return str
      .replace(/&/g, "&amp;")
      .replace(/</g, "&lt;")
      .replace(/>/g, "&gt;")
      .replace(/"/g, "&quot;")
      .replace(/'/g, "&#39;");
  }

  function renderInline(text) {
    const codeTokens = [];
    let safe = escapeHtml(text).replace(/`([^`]+)`/g, (_m, code) => {
      const idx = codeTokens.push(`<code>${code}</code>`) - 1;
      return `\u0000CODE${idx}\u0000`;
    });

    safe = safe.replace(/\[([^\]]+)\]\(([^)]+)\)/g, (_m, label, url) => {
      const trimmed = url.trim();
      if (/^https?:\/\//i.test(trimmed)) {
        return `<a href="${trimmed}" target="_blank" rel="noopener noreferrer">${label}</a>`;
      }
      return `<code>${label}</code>`;
    });

    safe = safe.replace(/\*\*([^*]+)\*\*/g, "<strong>$1</strong>");
    safe = safe.replace(/\u0000CODE(\d+)\u0000/g, (_m, idx) => codeTokens[Number(idx)]);
    return safe;
  }

  function renderMarkdown(rawMd) {
    const text = rawMd.replace(/^\uFEFF/, "").replace(/\r\n/g, "\n").replace(/\r/g, "\n");
    const lines = text.split("\n");
    const html = [];
    let i = 0;

    function isTableSeparator(line) {
      return /^\s*\|?\s*:?-{3,}:?\s*(\|\s*:?-{3,}:?\s*)+\|?\s*$/.test(line);
    }

    function splitTableRow(line) {
      return line
        .trim()
        .replace(/^\|/, "")
        .replace(/\|$/, "")
        .split("|")
        .map((cell) => cell.trim());
    }

    while (i < lines.length) {
      const line = lines[i];

      if (!line.trim()) {
        i += 1;
        continue;
      }

      // Fenced code block
      if (/^```/.test(line.trim())) {
        const codeLines = [];
        i += 1;
        while (i < lines.length && !/^```/.test(lines[i].trim())) {
          codeLines.push(lines[i]);
          i += 1;
        }
        i += 1;
        html.push(`<pre><code>${escapeHtml(codeLines.join("\n"))}</code></pre>`);
        continue;
      }

      // Horizontal rule
      if (/^(\-{3,}|\*{3,}|_{3,})\s*$/.test(line.trim())) {
        html.push("<hr>");
        i += 1;
        continue;
      }

      // Headings
      const headingMatch = line.match(/^(#{1,3})\s+(.*)$/);
      if (headingMatch) {
        const level = headingMatch[1].length;
        html.push(`<h${level}>${renderInline(headingMatch[2].trim())}</h${level}>`);
        i += 1;
        continue;
      }

      // Blockquote (including GitHub [!TIP] style)
      if (/^\s*>\s?/.test(line)) {
        const quoteLines = [];
        while (i < lines.length && /^\s*>\s?/.test(lines[i])) {
          const cleaned = lines[i].replace(/^\s*>\s?/, "");
          if (/^\[!(TIP|NOTE|IMPORTANT|WARNING|CAUTION)\]$/i.test(cleaned.trim())) {
            quoteLines.push("<strong>ポイント</strong>");
          } else {
            quoteLines.push(renderInline(cleaned));
          }
          i += 1;
        }
        html.push(`<blockquote>${quoteLines.join("<br>")}</blockquote>`);
        continue;
      }

      // Table
      if (line.includes("|") && i + 1 < lines.length && isTableSeparator(lines[i + 1])) {
        const headers = splitTableRow(line);
        i += 2;
        const rows = [];
        while (i < lines.length && lines[i].includes("|") && lines[i].trim()) {
          rows.push(splitTableRow(lines[i]));
          i += 1;
        }
        const thead = `<thead><tr>${headers.map((h) => `<th>${renderInline(h)}</th>`).join("")}</tr></thead>`;
        const tbody = `<tbody>${rows
          .map((row) => `<tr>${row.map((c) => `<td>${renderInline(c)}</td>`).join("")}</tr>`)
          .join("")}</tbody>`;
        html.push(`<div class="md-table-wrap"><table>${thead}${tbody}</table></div>`);
        continue;
      }

      // Unordered list
      if (/^\s*[-*]\s+/.test(line)) {
        const items = [];
        while (i < lines.length && /^\s*[-*]\s+/.test(lines[i])) {
          items.push(`<li>${renderInline(lines[i].replace(/^\s*[-*]\s+/, ""))}</li>`);
          i += 1;
        }
        html.push(`<ul>${items.join("")}</ul>`);
        continue;
      }

      // Ordered list
      if (/^\s*\d+\.\s+/.test(line)) {
        const items = [];
        while (i < lines.length && /^\s*\d+\.\s+/.test(lines[i])) {
          items.push(`<li>${renderInline(lines[i].replace(/^\s*\d+\.\s+/, ""))}</li>`);
          i += 1;
        }
        html.push(`<ol>${items.join("")}</ol>`);
        continue;
      }

      // Paragraph
      const paraLines = [];
      while (
        i < lines.length &&
        lines[i].trim() &&
        !/^(#{1,3}\s|```|\s*[-*]\s+|\s*\d+\.\s+|\s*>\s?|(\-{3,}|\*{3,}|_{3,})\s*$)/.test(lines[i])
      ) {
        if (lines[i].includes("|") && i + 1 < lines.length && isTableSeparator(lines[i + 1])) {
          break;
        }
        paraLines.push(renderInline(lines[i].trim()));
        i += 1;
      }
      html.push(`<p>${paraLines.join("<br>")}</p>`);
    }

    return `<div class="md-content">${html.join("\n")}</div>`;
  }

  function downloadIconSvg() {
    return `<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2.2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"></path><polyline points="7 10 12 15 17 10"></polyline><line x1="12" y1="15" x2="12" y2="3"></line></svg>`;
  }

  function renderFilters() {
    filterContainer.innerHTML = CATEGORIES.map((cat) => {
      const isActive = cat === activeCategory;
      return `<button type="button" class="chip${isActive ? " is-active" : ""}" role="tab" aria-selected="${isActive}" data-category="${escapeHtml(cat)}">${escapeHtml(cat)}</button>`;
    }).join("");
  }

  function renderTools() {
    const q = searchQuery.trim().toLowerCase();
    const filtered = TOOLS.filter((tool) => {
      if (activeCategory !== "すべて" && tool.category !== activeCategory) {
        return false;
      }
      if (!q) return true;
      const haystack = `${tool.name} ${tool.command} ${tool.category} ${tool.desc} ${tool.files.join(" ")}`.toLowerCase();
      return haystack.includes(q);
    });

    toolCountEl.textContent = filtered.length === TOOLS.length ? `全${TOOLS.length}件` : `${filtered.length} / ${TOOLS.length}件`;
    emptyStateEl.hidden = filtered.length > 0;

    toolListEl.innerHTML = filtered
      .map((tool) => {
        const filesHtml = tool.files
          .map(
            (file) =>
              `<a class="dl-link" href="./${encodeURI(file)}" download="${escapeHtml(file)}">${downloadIconSvg()}<span>${escapeHtml(file)}</span></a>`
          )
          .join("");
        const noteHtml = tool.note ? `<p class="tool-note">${escapeHtml(tool.note)}</p>` : "";
        return `
          <li class="tool-card${tool.featured ? " tool-card--featured" : ""}">
            <div class="tool-top">
              <span class="tool-cmd">${escapeHtml(tool.command)}</span>
              <h3 class="tool-name">${escapeHtml(tool.name)}</h3>
              <span class="tool-cat">${escapeHtml(tool.category)}</span>
            </div>
            <p class="tool-desc">${escapeHtml(tool.desc)}</p>
            <div class="tool-actions">
              <button type="button" class="btn btn--sm btn--manual" data-open-manual="${escapeHtml(tool.id)}">使い方を見る</button>
              <div class="dl-files">${filesHtml}</div>
            </div>
            ${noteHtml}
          </li>
        `;
      })
      .join("");
  }

  async function openManual({ title, command = "", path, files = [] }) {
    const reqId = ++activeRequestId;
    lastFocusedEl = document.activeElement;
    modalCmdEl.textContent = command;
    modalTitleEl.textContent = title;
    modalBodyEl.innerHTML = '<p class="loading-text">マニュアルを読み込んでいます...</p>';

    const footerFiles = files
      .map(
        (file) =>
          `<a class="dl-link" href="./${encodeURI(file)}" download="${escapeHtml(file)}">${downloadIconSvg()}<span>${escapeHtml(file)}</span></a>`
      )
      .join("");
    modalFooterEl.innerHTML = `
      <div class="dl-files">${footerFiles}</div>
      <button type="button" class="btn btn--sm btn--secondary" data-close-modal>閉じる</button>
    `;

    modalEl.hidden = false;
    document.body.classList.add("modal-open");
    modalCloseBtn.focus();

    try {
      let md = manualCache.get(path);
      if (md === undefined) {
        const res = await fetch(path, { cache: "no-cache" });
        if (!res.ok) throw new Error(`HTTP ${res.status}`);
        md = await res.text();
        manualCache.set(path, md);
      }
      if (reqId !== activeRequestId || modalEl.hidden) return;
      modalBodyEl.innerHTML = renderMarkdown(md);
      modalBodyEl.scrollTop = 0;
    } catch (_err) {
      if (reqId !== activeRequestId || modalEl.hidden) return;
      modalBodyEl.innerHTML = `<p>マニュアルの読み込みに失敗しました。通信環境を確認のうえ再度お試しください。</p>`;
    }
  }

  function closeManual() {
    activeRequestId += 1;
    if (modalEl.hidden) return;
    modalEl.hidden = true;
    document.body.classList.remove("modal-open");
    if (lastFocusedEl && typeof lastFocusedEl.focus === "function") {
      lastFocusedEl.focus();
    }
  }

  filterContainer.addEventListener("click", (event) => {
    const btn = event.target.closest("[data-category]");
    if (!btn) return;
    activeCategory = btn.dataset.category;
    renderFilters();
    renderTools();
  });

  searchInput.addEventListener("input", (event) => {
    searchQuery = event.target.value;
    renderTools();
  });

  toolListEl.addEventListener("click", (event) => {
    const btn = event.target.closest("[data-open-manual]");
    if (!btn) return;
    const tool = TOOLS.find((t) => t.id === btn.dataset.openManual);
    if (!tool) return;
    openManual({
      title: `${tool.name} の使い方`,
      command: tool.command,
      path: tool.manual,
      files: tool.files,
    });
  });

  openChangelogBtn.addEventListener("click", () => {
    openManual({
      title: "変更履歴（CHANGELOG）",
      command: "履歴",
      path: "./CHANGELOG.md",
      files: [],
    });
  });

  modalCloseBtn.addEventListener("click", closeManual);
  modalEl.addEventListener("click", (event) => {
    if (event.target === modalEl || event.target.closest("[data-close-modal]")) {
      closeManual();
    }
  });

  document.addEventListener("keydown", (event) => {
    if (event.key === "Escape") {
      closeManual();
    }
  });

  renderFilters();
  renderTools();
})();
