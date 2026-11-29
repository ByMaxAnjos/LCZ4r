/* LCZ4Everyone landing enhancements: dark-mode toggle, mobile menu, code tabs,
   LCZ mosaic, live GitHub stars, scroll reveal, ?lang= URLs, i18n of [data-e].
   The page itself is rendered by the design-tool runtime (React), so everything
   here uses event delegation and waits for the first render. */
(function () {
  "use strict";
  var doc = document.documentElement;

  var STR = {
    en: {
      skip: "Skip to main content", theme: "Toggle dark mode", menu: "Menu",
      demo_hint: "Illustrative LCZ transect of a coastal city · hover or tap a cell",
      st_tools: "implementations", st_classes: "LCZ classes", st_params: "morphological parameters", st_stars: "GitHub stars",
      tabs_eye: "Same analysis, any tool", tabs_title: "Download and map the LCZs of Natal",
      copy: "Copy", copied: "Copied",
      q1: "Open the Processing Toolbox (Ctrl+Alt+T).",
      q2: "Go to LCZ4r General Functions → Download LCZ map (Global).",
      q3: "Type Natal in City and choose where to save the map.",
      q4: "Click Run. The LCZ raster is added to your project.",
      s1: "Open LCZ Studio and pick the Get Global LCZ Map tool.",
      s2: "Type Natal in the city field.",
      s3: "Click Run. The map opens in the viewer, ready to style and export."
    },
    pt: {
      skip: "Ir para o conteúdo principal", theme: "Alternar modo escuro", menu: "Menu",
      demo_hint: "Transecto ilustrativo de LCZ de uma cidade costeira · passe o mouse ou toque numa célula",
      st_tools: "implementações", st_classes: "classes LCZ", st_params: "parâmetros morfológicos", st_stars: "estrelas no GitHub",
      tabs_eye: "A mesma análise, em qualquer ferramenta", tabs_title: "Baixe e mapeie as LCZ de Natal",
      copy: "Copiar", copied: "Copiado",
      q1: "Abra a Caixa de Ferramentas de Processamento (Ctrl+Alt+T).",
      q2: "Vá em LCZ4r General Functions → Download LCZ map (Global).",
      q3: "Digite Natal em City e escolha onde salvar o mapa.",
      q4: "Clique em Executar. O raster LCZ é adicionado ao projeto.",
      s1: "Abra o LCZ Studio e escolha a ferramenta Get Global LCZ Map.",
      s2: "Digite Natal no campo da cidade.",
      s3: "Clique em Executar. O mapa abre no visualizador, pronto para estilizar e exportar."
    },
    es: {
      skip: "Saltar al contenido principal", theme: "Cambiar modo oscuro", menu: "Menú",
      demo_hint: "Transecto ilustrativo de LCZ de una ciudad costera · pasa el ratón o toca una celda",
      st_tools: "implementaciones", st_classes: "clases LCZ", st_params: "parámetros morfológicos", st_stars: "estrellas en GitHub",
      tabs_eye: "El mismo análisis, en cualquier herramienta", tabs_title: "Descarga y mapea las LCZ de Natal",
      copy: "Copiar", copied: "Copiado",
      q1: "Abre la Caja de herramientas de Procesos (Ctrl+Alt+T).",
      q2: "Ve a LCZ4r General Functions → Download LCZ map (Global).",
      q3: "Escribe Natal en City y elige dónde guardar el mapa.",
      q4: "Pulsa Ejecutar. El ráster LCZ se añade al proyecto.",
      s1: "Abre LCZ Studio y elige la herramienta Get Global LCZ Map.",
      s2: "Escribe Natal en el campo de la ciudad.",
      s3: "Pulsa Ejecutar. El mapa se abre en el visor, listo para estilizar y exportar."
    },
    zh: {
      skip: "跳到主要内容", theme: "切换深色模式", menu: "菜单",
      demo_hint: "沿海城市的示意性 LCZ 剖面 · 悬停或点按单元格",
      st_tools: "种实现方式", st_classes: "个 LCZ 类别", st_params: "项形态参数", st_stars: "GitHub 星标",
      tabs_eye: "同一分析，任选工具", tabs_title: "下载并绘制纳塔尔的 LCZ 地图",
      copy: "复制", copied: "已复制",
      q1: "打开处理工具箱（Ctrl+Alt+T）。",
      q2: "进入 LCZ4r General Functions → Download LCZ map (Global)。",
      q3: "在 City 中输入 Natal，并选择地图保存位置。",
      q4: "点击运行，LCZ 栅格将添加到项目中。",
      s1: "打开 LCZ Studio，选择 Get Global LCZ Map 工具。",
      s2: "在城市字段中输入 Natal。",
      s3: "点击运行，地图在查看器中打开，可直接设置样式并导出。"
    }
  };

  var CODES = ["1","2","3","4","5","6","7","8","9","10","A","B","C","D","E","F","G"];
  var NAMES = {
    en: ["Compact highrise","Compact midrise","Compact lowrise","Open highrise","Open midrise","Open lowrise","Lightweight lowrise","Large lowrise","Sparsely built","Heavy industry","Dense trees","Scattered trees","Bush, scrub","Low plants","Bare rock or paved","Bare soil or sand","Water"],
    pt: ["Compacta alta","Compacta média","Compacta baixa","Aberta alta","Aberta média","Aberta baixa","Baixa leve","Grande baixa","Esparsamente construída","Indústria pesada","Árvores densas","Árvores esparsas","Arbustos","Plantas rasteiras","Rocha ou pavimento","Solo exposto ou areia","Água"],
    es: ["Compacta alta","Compacta media","Compacta baja","Abierta alta","Abierta media","Abierta baja","Baja ligera","Grande baja","Escasamente construida","Industria pesada","Árboles densos","Árboles dispersos","Matorral","Plantas bajas","Roca o pavimento","Suelo desnudo o arena","Agua"],
    zh: ["紧凑高层","紧凑中层","紧凑低层","开敞高层","开敞中层","开敞低层","轻型低层","大型低层","稀疏建成区","重工业区","密林","疏林","灌丛","低矮植被","裸岩或硬化地面","裸土或沙地","水体"]
  };

  function lang() { var l = doc.getAttribute("lang") || "en"; return STR[l] ? l : "en"; }
  function t(key) { return STR[lang()][key] || STR.en[key] || ""; }

  /* ---------- theme ---------- */
  var mq = window.matchMedia ? window.matchMedia("(prefers-color-scheme: dark)") : null;
  function stored(k) { try { return localStorage.getItem(k); } catch (e) { return null; } }
  function applyTheme() {
    var s = stored("lcz4e-theme");
    var dark = s ? s === "dark" : !!(mq && mq.matches);
    doc.classList.toggle("dark", dark);
    document.querySelectorAll(".lcz-theme").forEach(function (b) { b.textContent = dark ? "☀" : "☾"; });
  }
  if (mq && mq.addEventListener) mq.addEventListener("change", applyTheme);

  /* ---------- i18n of our own strings ---------- */
  function translate() {
    document.querySelectorAll("[data-e]").forEach(function (el) { el.textContent = t(el.getAttribute("data-e")); });
    document.querySelectorAll("[data-e-label]").forEach(function (el) { el.setAttribute("aria-label", t(el.getAttribute("data-e-label"))); });
  }

  /* ---------- mosaic ---------- */
  function showCell(cell) {
    var mosaic = document.querySelector(".lcz-mosaic");
    var out = document.querySelector(".lcz-demo-pick");
    if (!mosaic || !out) return;
    mosaic.querySelectorAll("i.on").forEach(function (c) { c.classList.remove("on"); });
    if (!cell) { mosaic.classList.remove("dim"); out.textContent = ""; return; }
    var k = +cell.getAttribute("data-c");
    mosaic.querySelectorAll('i[data-c="' + k + '"]').forEach(function (c) { c.classList.add("on"); });
    mosaic.classList.add("dim");
    out.innerHTML = "<b>LCZ " + CODES[k] + "</b> · " + (NAMES[lang()] || NAMES.en)[k];
  }

  /* ---------- GitHub stars (live, cached per session) ---------- */
  function loadStars() {
    var el = document.querySelector("[data-stars]");
    if (!el) return;
    var cached = null;
    try { cached = sessionStorage.getItem("lcz4e-stars"); } catch (e) {}
    if (cached) { el.textContent = cached; return; }
    var repos = ["LCZ4r", "LCZ4py", "lcz-studio", "QGIS-LCZ4r-Multilingual", "clima-urbano-interativo"];
    Promise.all(repos.map(function (r) {
      return fetch("https://api.github.com/repos/ByMaxAnjos/" + r).then(function (res) { return res.ok ? res.json() : {}; })
        .then(function (j) { return j.stargazers_count || 0; }, function () { return 0; });
    })).then(function (n) {
      var total = n.reduce(function (a, b) { return a + b; }, 0);
      if (!total) { el.closest("div").hidden = true; return; } // rate-limited or offline: drop the tile
      el.textContent = String(total);
      try { sessionStorage.setItem("lcz4e-stars", String(total)); } catch (e) {}
    });
  }

  /* ---------- scroll reveal ---------- */
  function reveal() {
    if (!("IntersectionObserver" in window)) return;
    if (window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches) return;
    var els = document.querySelectorAll("#dc-root section > div > *, #dc-root article");
    var io = new IntersectionObserver(function (entries) {
      entries.forEach(function (e) { if (e.isIntersecting) { e.target.classList.add("in"); io.unobserve(e.target); } });
    }, { rootMargin: "0px 0px -8% 0px" });
    els.forEach(function (el) { el.classList.add("rv"); io.observe(el); });
    doc.classList.add("reveal-on");
  }

  /* ---------- clicks (delegated: the runtime may re-render nodes) ---------- */
  document.addEventListener("click", function (e) {
    var el = e.target.closest ? e.target : e.target.parentElement;
    if (!el) return;
    if (el.closest(".lcz-theme")) {
      try { localStorage.setItem("lcz4e-theme", doc.classList.contains("dark") ? "light" : "dark"); } catch (err) {}
      applyTheme();
      return;
    }
    if (el.closest(".lcz-menu")) { doc.classList.toggle("nav-open"); return; }
    if (el.closest('header nav > a[href^="#"]')) doc.classList.remove("nav-open");
    var lb = el.closest("[data-lang-btn]");
    if (lb) {
      var u = new URL(location.href);
      u.searchParams.set("lang", lb.getAttribute("data-lang-btn"));
      history.replaceState(null, "", u);
      return;
    }
    var tab = el.closest('.lcz-tabs [role="tab"]');
    if (tab) {
      var box = tab.closest(".lcz-tabs");
      box.querySelectorAll('[role="tab"]').forEach(function (b) { b.setAttribute("aria-selected", String(b === tab)); });
      box.querySelectorAll("[data-panel]").forEach(function (p) { p.hidden = p.getAttribute("data-panel") !== tab.getAttribute("data-tab"); });
      return;
    }
    var cp = el.closest(".lcz-copy");
    if (cp) {
      var panel = cp.closest(".lcz-tabs").querySelector("[data-panel]:not([hidden])");
      if (panel && navigator.clipboard) {
        navigator.clipboard.writeText(panel.innerText.trim()).then(function () {
          cp.textContent = t("copied");
          setTimeout(function () { cp.textContent = t("copy"); }, 1500);
        });
      }
      return;
    }
    var cell = el.closest(".lcz-mosaic > i");
    showCell(cell || null);
  });
  document.addEventListener("mouseover", function (e) {
    var cell = e.target.closest && e.target.closest(".lcz-mosaic > i");
    if (cell) showCell(cell);
  });
  document.addEventListener("mouseout", function (e) {
    if (e.target.closest && e.target.closest(".lcz-mosaic") && !(e.relatedTarget && e.relatedTarget.closest && e.relatedTarget.closest(".lcz-mosaic"))) showCell(null);
  });

  /* ---------- boot after the runtime's first render ---------- */
  function ready() {
    applyTheme();
    translate();
    reveal();
    loadStars();
    // the page's own language switch sets <html lang>; follow it
    new MutationObserver(function () { translate(); showCell(null); }).observe(doc, { attributes: true, attributeFilter: ["lang"] });
  }
  function waitForRender() {
    if (document.querySelector("#dc-root section")) return ready();
    var mo = new MutationObserver(function () {
      if (document.querySelector("#dc-root section")) { mo.disconnect(); ready(); }
    });
    mo.observe(document.documentElement, { childList: true, subtree: true });
  }
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", waitForRender);
  else waitForRender();
})();
