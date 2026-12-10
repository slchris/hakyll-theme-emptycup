(function () {
  "use strict";

  var root = document.documentElement;
  var body = document.body;

  function currentTheme() {
    var attr = root.getAttribute("data-theme");
    if (attr === "light" || attr === "dark") return attr;
    return window.matchMedia && window.matchMedia("(prefers-color-scheme: dark)").matches ? "dark" : "light";
  }

  /* ---------------------------------------------------------------------
     Theme toggle
     --------------------------------------------------------------------- */
  function setTheme(theme) {
    root.setAttribute("data-theme", theme);
    try {
      localStorage.setItem("theme", theme);
    } catch (e) {}
    if (typeof window.__emptycupLoadComments === "function") {
      window.__emptycupLoadComments();
    }
    rerenderMermaid();
  }

  document.querySelectorAll(".theme-toggle").forEach(function (button) {
    button.addEventListener("click", function () {
      setTheme(currentTheme() === "dark" ? "light" : "dark");
    });
  });

  /* ---------------------------------------------------------------------
     Article layout: default / full width
     The page reflows when the layout changes. Find the article block at
     the header's bottom edge and how far down it the edge falls, then
     scroll by the difference so the reader keeps their place.
     --------------------------------------------------------------------- */
  var layoutToggle = document.querySelector(".layout-toggle");
  if (layoutToggle) {
    function readingPosition() {
      var siteHeader = document.querySelector(".site-header");
      var edge = siteHeader ? siteHeader.getBoundingClientRect().bottom : 0;
      var blocks = document.querySelectorAll(".article > :not(.article-body), .article-body > *");
      for (var i = 0; i < blocks.length; i++) {
        var box = blocks[i].getBoundingClientRect();
        if (box.bottom > edge) {
          return { block: blocks[i], fraction: box.height ? Math.max(0, (edge - box.top) / box.height) : 0 };
        }
      }
      return null;
    }
    function offsetOf(position) {
      var box = position.block.getBoundingClientRect();
      return box.top + position.fraction * box.height;
    }
    layoutToggle.addEventListener("click", function () {
      var full = root.getAttribute("data-layout") !== "full";
      var position = readingPosition();
      var before = position && offsetOf(position);
      if (full) {
        root.setAttribute("data-layout", "full");
      } else {
        root.removeAttribute("data-layout");
      }
      if (position) {
        root.style.scrollBehavior = "auto";
        window.scrollBy(0, offsetOf(position) - before);
        root.style.scrollBehavior = "";
      }
      try {
        localStorage.setItem("layout", full ? "full" : "default");
      } catch (e) {}
    });
  }

  /* ---------------------------------------------------------------------
     Mobile navigation
     --------------------------------------------------------------------- */
  var header = document.querySelector(".site-header");
  var navToggle = document.querySelector(".nav-toggle");
  if (header && navToggle) {
    var mobileNav = header.querySelector(".mobile-nav");
    var setNav = function (open) {
      header.classList.toggle("nav-open", open);
      navToggle.setAttribute("aria-expanded", String(open));
    };
    navToggle.addEventListener("click", function () {
      setNav(!header.classList.contains("nav-open"));
    });
    document.querySelectorAll(".mobile-nav a").forEach(function (link) {
      link.addEventListener("click", function () {
        setNav(false);
      });
    });
    /* Esc closes the menu. Its links are hidden once it closes, so if focus was on one of them
       (or on nothing: Safari doesn't focus a button you click) it goes back to the menu button;
       focus anywhere else stays where it is. */
    document.addEventListener("keydown", function (event) {
      if (event.key !== "Escape" || !header.classList.contains("nav-open")) return;
      var active = document.activeElement;
      var lost = !active || active === document.body || (mobileNav && mobileNav.contains(active));
      setNav(false);
      if (lost) navToggle.focus();
    });
  }

  /* ---------------------------------------------------------------------
     Back to top
     --------------------------------------------------------------------- */
  var backToTop = document.getElementById("back-to-top");
  function updateBackToTop() {
    if (backToTop) backToTop.classList.toggle("visible", window.scrollY > 400);
  }
  window.addEventListener("scroll", updateBackToTop, { passive: true });
  updateBackToTop();

  /* ---------------------------------------------------------------------
     TOC scroll spy
     The current section is the last heading in the TOC whose top is
     within 120px of the top of the window (a followed TOC link lands its
     heading at 76px). At the end of the page, where the last sections may
     be too short to get that far, it is the last heading in view. Levels
     the stylesheet hides from the TOC don't count. The rail scrolls to
     keep the current section in view, also when the window is resized.
     --------------------------------------------------------------------- */
  var tocLinks = document.querySelectorAll(".toc-content a[href^='#']");
  if (tocLinks.length) {
    var byHeading = new Map();
    var headings = [];
    tocLinks.forEach(function (link) {
      if (window.getComputedStyle(link.parentNode.parentNode).display === "none") return;
      var id;
      try {
        id = decodeURIComponent(link.getAttribute("href").slice(1));
      } catch (e) {
        id = link.getAttribute("href").slice(1);
      }
      var heading = id && document.getElementById(id);
      if (!heading) return;
      if (!byHeading.has(heading)) {
        byHeading.set(heading, []);
        headings.push(heading);
      }
      byHeading.get(heading).push(link);
    });

    var tocRail = document.querySelector(".toc-rail");
    var currentHeading = null;

    function followInRail(link) {
      if (!tocRail.clientHeight) return;
      var rail = tocRail.getBoundingClientRect();
      var box = link.getBoundingClientRect();
      if (box.top >= rail.top + 48 && box.bottom <= rail.bottom - 24) return;
      tocRail.scrollTop += box.top - rail.top - rail.height / 3;
    }

    function updateToc() {
      var heading = null;
      for (var i = 0; i < headings.length; i++) {
        var box = headings[i].getBoundingClientRect();
        if (!box.height) continue;
        if (box.top > 120) break;
        heading = headings[i];
      }
      if (window.scrollY > 0 && window.scrollY + window.innerHeight >= document.documentElement.scrollHeight - 2) {
        for (var j = headings.length - 1; j >= 0; j--) {
          var last = headings[j].getBoundingClientRect();
          if (last.height && last.top < window.innerHeight) {
            heading = headings[j];
            break;
          }
        }
      }
      if (heading === currentHeading) return;
      if (currentHeading) {
        byHeading.get(currentHeading).forEach(function (link) {
          link.classList.remove("active");
        });
      }
      currentHeading = heading;
      if (!heading) {
        if (tocRail) tocRail.scrollTop = 0;
        return;
      }
      byHeading.get(heading).forEach(function (link) {
        link.classList.add("active");
        if (tocRail && tocRail.contains(link)) followInRail(link);
      });
    }

    var tocFrame = 0;
    window.addEventListener("scroll", function () {
      if (tocFrame) return;
      tocFrame = window.requestAnimationFrame(function () {
        tocFrame = 0;
        updateToc();
      });
    }, { passive: true });
    window.addEventListener("resize", function () {
      updateToc();
      if (!currentHeading || !tocRail) return;
      byHeading.get(currentHeading).forEach(function (link) {
        if (tocRail.contains(link)) followInRail(link);
      });
    });
    updateToc();
  }

  /* ---------------------------------------------------------------------
     Code blocks: copy + collapse
     --------------------------------------------------------------------- */
  var copyEnabled = body.getAttribute("data-code-copy") === "true";
  var maxLines = parseInt(body.getAttribute("data-max-code-lines") || "0", 10);
  /* {n} in the expand label stands for the block's line count. */
  var expandLabel = body.getAttribute("data-label-expand") || "Expand ({n} lines)";
  var collapseLabel = body.getAttribute("data-label-collapse") || "Collapse";
  var copiedLabel = body.getAttribute("data-label-copied") || "Copied";
  var copyFailedLabel = body.getAttribute("data-label-copy-failed") || "Copy failed";
  var codeBlocks = document.querySelectorAll(".article-body pre:not(.mermaid)");

  /* A copy only swaps the button's icon; this hidden status line also
     tells screen readers whether it worked. */
  var copyStatus = null;
  var copyStatusTimer = null;
  if (copyEnabled && codeBlocks.length) {
    copyStatus = document.createElement("div");
    copyStatus.className = "visually-hidden";
    copyStatus.setAttribute("role", "status");
    body.appendChild(copyStatus);
  }

  /* Emptied first, so the same message twice in a row is read out again. */
  function announceCopy(message) {
    clearTimeout(copyStatusTimer);
    copyStatus.textContent = "";
    copyStatusTimer = setTimeout(function () {
      copyStatus.textContent = message;
      copyStatusTimer = setTimeout(function () {
        copyStatus.textContent = "";
      }, 2000);
    }, 100);
  }

  codeBlocks.forEach(function (pre, index) {
    var block = pre.closest(".highlight");
    if (!block) {
      block = document.createElement("div");
      block.className = "code-block";
      pre.parentNode.insertBefore(block, pre);
      block.appendChild(pre);
    }

    if (copyEnabled) {
      var copyButton = document.createElement("button");
      var resultTimer = null;
      copyButton.type = "button";
      copyButton.className = "icon-button copy-code-button";
      copyButton.setAttribute("aria-label", body.getAttribute("data-label-copy") || "Copy code");
      copyButton.innerHTML =
        '<svg class="icon icon-copy" viewBox="0 0 24 24" aria-hidden="true"><use href="#i-copy"/></svg>' +
        '<svg class="icon icon-check" viewBox="0 0 24 24" aria-hidden="true"><use href="#i-check"/></svg>' +
        '<svg class="icon icon-fail" viewBox="0 0 24 24" aria-hidden="true"><use href="#i-x"/></svg>';
      block.appendChild(copyButton);
      /* The result shows on the button for two seconds, a tick or (copying failed) a red cross,
         and is read out through the status region */
      var showResult = function (state, message) {
        copyButton.classList.remove("copied", "copy-failed");
        copyButton.classList.add(state);
        announceCopy(message);
        clearTimeout(resultTimer);
        resultTimer = setTimeout(function () {
          copyButton.classList.remove(state);
        }, 2000);
      };
      copyButton.addEventListener("click", function () {
        var text = pre.innerText;
        var done = function () {
          showResult("copied", copiedLabel);
        };
        var failed = function () {
          showResult("copy-failed", copyFailedLabel);
        };
        if (navigator.clipboard && navigator.clipboard.writeText) {
          navigator.clipboard.writeText(text).then(done, failed);
        } else {
          /* No Clipboard API (old browsers, pages served over plain http): copy from a
             throwaway textarea. Fixed and off to the side, so selecting it doesn't scroll
             the page; read-only, so phones don't bring up the keyboard; 12pt, so iOS doesn't
             zoom. Focus goes back to where it was (the button) afterwards. */
          var focused = document.activeElement;
          var area = document.createElement("textarea");
          area.value = text;
          area.setAttribute("readonly", "");
          area.style.position = "fixed";
          area.style.top = "0";
          area.style.left = "-9999px";
          area.style.fontSize = "12pt";
          document.body.appendChild(area);
          area.select();
          area.setSelectionRange(0, text.length);
          var copied = false;
          try {
            copied = document.execCommand("copy");
          } catch (e) {}
          document.body.removeChild(area);
          if (focused && focused.focus) focused.focus({ preventScroll: true });
          if (copied) done();
          else failed();
        }
      });
    }

    if (maxLines > 0) {
      var lineCount = pre.textContent.replace(/\n$/, "").split("\n").length;
      if (lineCount > maxLines) {
        var style = window.getComputedStyle(pre);
        var lineHeight = parseFloat(style.lineHeight) || 22;
        var collapsedHeight = Math.ceil(lineHeight * maxLines + parseFloat(style.paddingTop) + parseFloat(style.paddingBottom));
        block.classList.add("is-collapsed");
        pre.style.maxHeight = collapsedHeight + "px";
        var expandButton = document.createElement("button");
        expandButton.type = "button";
        expandButton.className = "code-expand-button";
        var expandText = expandLabel.split("{n}").join(lineCount);
        expandButton.textContent = expandText;
        if (!pre.id) pre.id = "code-block-" + (index + 1);
        expandButton.setAttribute("aria-controls", pre.id);
        expandButton.setAttribute("aria-expanded", "false");
        block.appendChild(expandButton);
        expandButton.addEventListener("click", function () {
          var collapsed = block.classList.toggle("is-collapsed");
          pre.style.maxHeight = collapsed ? collapsedHeight + "px" : "none";
          expandButton.textContent = collapsed ? expandText : collapseLabel;
          expandButton.setAttribute("aria-expanded", String(!collapsed));
        });
      }
    }
  });

  /* ---------------------------------------------------------------------
     Shell command emphasis
     Chroma deliberately leaves external commands (docker, curl, …) as
     plain text. Add a class so they read like commands, not output.
     --------------------------------------------------------------------- */
  function enhanceShellCommands() {
    var selector = [
      "code.language-bash",
      "code.language-shell",
      "code.language-sh",
      "code.language-zsh",
      "code[data-lang='bash']",
      "code[data-lang='shell']",
      "code[data-lang='sh']",
      "code[data-lang='zsh']"
    ].join(",");

    document.querySelectorAll(selector).forEach(function (code) {
      code.querySelectorAll(".line .cl").forEach(function (line) {
        var node = line.firstChild;
        if (!node || node.nodeType !== 3) return;
        var match = node.nodeValue.match(/^(\s*)(?:(\$|>)\s+)?([A-Za-z0-9_./-]+)/);
        if (!match) return;
        var prefix = match[1] + (match[2] ? match[2] + " " : "");
        var command = match[3];
        if (!command || command.charAt(0) === "#") return;
        var span = document.createElement("span");
        span.className = "sh-cmd";
        span.textContent = command;
        node.nodeValue = node.nodeValue.slice(prefix.length + command.length);
        if (prefix) line.insertBefore(document.createTextNode(prefix), node);
        line.insertBefore(span, node);
      });
    });
  }

  /* ---------------------------------------------------------------------
     Sortable tables
     --------------------------------------------------------------------- */
  if (body.getAttribute("data-table-sort") === "true") {
    document.querySelectorAll(".article-body table").forEach(function (table) {
      var headers = table.querySelectorAll("thead th");
      if (!headers.length) return;
      headers.forEach(function (th, index) {
        th.classList.add("sortable");
        var direction = 0;
        th.addEventListener("click", function () {
          direction = direction === 1 ? -1 : 1;
          headers.forEach(function (other) {
            other.removeAttribute("data-sort");
          });
          th.setAttribute("data-sort", direction === 1 ? "asc" : "desc");
          var tbody = table.querySelector("tbody");
          if (!tbody) return;
          var rows = Array.prototype.slice.call(tbody.querySelectorAll("tr"));
          var value = function (row) {
            var cell = row.children[index];
            var text = cell ? cell.textContent.trim() : "";
            var numeric = text.replace(/[^0-9.\-]/g, "");
            if (text !== "" && numeric !== "" && /^[-+]?[0-9.,\s\-]+$/.test(text)) {
              return parseFloat(numeric);
            }
            return text.toLowerCase();
          };
          rows.sort(function (a, b) {
            var va = value(a);
            var vb = value(b);
            if (typeof va === "number" && typeof vb === "number") return (va - vb) * direction;
            return String(va).localeCompare(String(vb)) * direction;
          });
          rows.forEach(function (row) {
            tbody.appendChild(row);
          });
        });
      });
    });
  }

  /* ---------------------------------------------------------------------
     Lightbox
     --------------------------------------------------------------------- */
  if (body.getAttribute("data-lightbox") === "true") {
    var closeLabel = body.getAttribute("data-label-close-image") || "Close image";
    var previewLabel = body.getAttribute("data-label-image-preview") || "Image preview";
    var activeTrigger = null;

    function imageSources(img) {
      var sources = [img.currentSrc || img.src];
      var original = img.getAttribute("data-original");
      if (original) {
        try {
          sources.push(new URL(original, window.location.href).href);
        } catch (e) {}
      }
      return sources;
    }

    function isImageLink(link, img) {
      if (!link) return false;
      var href = link.getAttribute("href");
      if (!href || href.charAt(0) === "#") return false;
      var absolute;
      try {
        absolute = new URL(href, window.location.href).href;
      } catch (e) {
        return false;
      }
      if (imageSources(img).indexOf(absolute) !== -1) return true;
      return /\.(png|jpe?g|webp|gif|svg|avif)(?:[?#]|$)/i.test(absolute);
    }

    function openImage(img, trigger) {
      activeTrigger = trigger || img;
      var overlay = document.createElement("div");
      overlay.className = "lightbox-overlay";
      overlay.setAttribute("role", "dialog");
      overlay.setAttribute("aria-modal", "true");
      overlay.setAttribute("aria-label", previewLabel);

      var closeButton = document.createElement("button");
      closeButton.type = "button";
      closeButton.className = "icon-button lightbox-close";
      closeButton.setAttribute("aria-label", closeLabel);
      closeButton.innerHTML = '<svg class="icon" viewBox="0 0 24 24" aria-hidden="true"><use href="#i-x"/></svg>';

      var large = document.createElement("img");
      large.src = img.getAttribute("data-original") || img.currentSrc || img.src;
      large.alt = img.alt || "";

      overlay.appendChild(closeButton);
      overlay.appendChild(large);
      document.body.appendChild(overlay);
      document.body.classList.add("lightbox-open");

      function close() {
        overlay.remove();
        document.body.classList.remove("lightbox-open");
        document.removeEventListener("keydown", onKey);
        if (activeTrigger && typeof activeTrigger.focus === "function") {
          activeTrigger.focus();
        }
        activeTrigger = null;
      }

      function onKey(event) {
        if (event.key === "Escape") close();
        if (event.key === "Tab") {
          event.preventDefault();
          closeButton.focus();
        }
      }

      overlay.addEventListener("click", close);
      large.addEventListener("click", function (event) {
        event.stopPropagation();
      });
      closeButton.addEventListener("click", function (event) {
        event.stopPropagation();
        close();
      });
      document.addEventListener("keydown", onKey);
      closeButton.focus();
    }

    document.querySelectorAll(".article-body img").forEach(function (img) {
      var link = img.closest("a");
      if (link && !isImageLink(link, img)) return;
      img.style.cursor = "zoom-in";
      if (link) {
        /* The link is a Tab stop already, and Enter on it is a click: no second stop on the image */
        link.addEventListener("click", function (event) {
          event.preventDefault();
          openImage(img, link);
        });
        return;
      }
      img.addEventListener("click", function () {
        openImage(img, img);
      });
      img.setAttribute("tabindex", "0");
      img.addEventListener("keydown", function (event) {
        if (event.key === "Enter" || event.key === " ") {
          event.preventDefault();
          openImage(img, img);
        }
      });
    });
  }

  /* ---------------------------------------------------------------------
     Mermaid
     --------------------------------------------------------------------- */
  function initMermaid() {
    if (!window.__emptycupMermaid || !window.mermaid) return;
    document.querySelectorAll("pre.mermaid").forEach(function (pre) {
      if (!pre.getAttribute("data-src")) pre.setAttribute("data-src", pre.textContent);
    });
    window.mermaid.initialize({
      startOnLoad: false,
      securityLevel: "strict",
      theme: currentTheme() === "dark" ? "dark" : "default"
    });
    var nodes = Array.prototype.slice.call(document.querySelectorAll("pre.mermaid:not([data-processed])"));
    if (nodes.length) {
      window.mermaid.run({ nodes: nodes }).catch(function (error) {
        console.error("mermaid render failed", error);
      }).then(function () {
        /* A block that didn't end up with a drawing is one Mermaid couldn't draw.
           Put its source back and have the stylesheet show it as code, under a note. */
        nodes.forEach(function (pre) {
          var first = pre.firstElementChild;
          var drawn = !!first && first.nodeName.toLowerCase() === "svg";
          if (drawn) return;
          pre.textContent = pre.getAttribute("data-src") || "";
          showMermaidSource([pre], true);
        });
        fitMermaid();
        watchMermaidWidth();
      });
    }
  }

  /* 过宽的图（比如参与者很多的时序图）按容器宽度缩小后字会小到看不清。
     缩放比例低于 MERMAID_MIN_SCALE 时改用固定宽度，由 pre 横向滚动。 */
  var MERMAID_MIN_SCALE = 0.75;
  function fitMermaid() {
    document.querySelectorAll("pre.mermaid").forEach(function (pre) {
      var svg = pre.querySelector("svg");
      var box = svg && svg.viewBox && svg.viewBox.baseVal;
      if (!box || !box.width) return;
      if (!svg.hasAttribute("data-max-width")) svg.setAttribute("data-max-width", svg.style.maxWidth || "");
      var style = window.getComputedStyle(pre);
      var avail = pre.clientWidth - (parseFloat(style.paddingLeft) || 0) - (parseFloat(style.paddingRight) || 0);
      var wide = avail > 0 && avail < box.width * MERMAID_MIN_SCALE;
      svg.style.width = wide ? Math.round(box.width * MERMAID_MIN_SCALE) + "px" : "";
      svg.style.maxWidth = wide ? "none" : svg.getAttribute("data-max-width");
      pre.classList.toggle("mermaid-wide", wide);
      if (wide) pre.setAttribute("tabindex", "0");
      else pre.removeAttribute("tabindex");
    });
  }

  var mermaidWatching = false;
  function watchMermaidWidth() {
    if (mermaidWatching) return;
    mermaidWatching = true;
    if (!("ResizeObserver" in window)) {
      window.addEventListener("resize", fitMermaid);
      return;
    }
    var queued = false;
    var observer = new ResizeObserver(function () {
      if (queued) return;
      queued = true;
      window.requestAnimationFrame(function () {
        queued = false;
        fitMermaid();
      });
    });
    document.querySelectorAll("pre.mermaid").forEach(function (pre) {
      observer.observe(pre);
    });
  }

  function rerenderMermaid() {
    if (!window.__emptycupMermaid || !window.mermaid) return;
    document.querySelectorAll("pre.mermaid").forEach(function (pre) {
      var source = pre.getAttribute("data-src");
      if (!source) return;
      pre.removeAttribute("data-processed");
      pre.classList.remove("mermaid-failed");
      pre.removeAttribute("data-failed");
      pre.textContent = source;
    });
    initMermaid();
  }

  /* Mermaid isn't going to draw these diagrams: have the stylesheet show their
     source as code instead of the "loading" note. failed means Mermaid was meant to
     draw them and couldn't (the script didn't load, or it rejected the source); the
     stylesheet then also puts a note above the source. Diagrams turned off get no note. */
  var diagramFailedLabel = body.getAttribute("data-label-diagram-failed") || "";
  function showMermaidSource(nodes, failed) {
    nodes.forEach(function (pre) {
      pre.classList.add("mermaid-failed");
      if (failed && diagramFailedLabel) pre.setAttribute("data-failed", diagramFailedLabel);
    });
  }

  var mermaidLoading = false;
  function loadMermaid() {
    if (!window.__emptycupMermaid || window.mermaid || mermaidLoading) return;
    if (!window.__emptycupMermaidSrc) return;
    mermaidLoading = true;
    var script = document.createElement("script");
    script.async = true;
    script.src = window.__emptycupMermaidSrc;
    if (window.__emptycupMermaidIntegrity) {
      script.integrity = window.__emptycupMermaidIntegrity;
      script.crossOrigin = "anonymous";
    }
    script.onload = function () {
      mermaidLoading = false;
      if (window.mermaid) initMermaid();
      else showMermaidSource(document.querySelectorAll("pre.mermaid"), true);
    };
    script.onerror = function () {
      mermaidLoading = false;
      showMermaidSource(document.querySelectorAll("pre.mermaid"), true);
    };
    document.head.appendChild(script);
  }

  function startMermaid() {
    var nodes = document.querySelectorAll("pre.mermaid");
    if (!nodes.length) return;
    if (!window.__emptycupMermaid) {
      showMermaidSource(nodes);
      return;
    }
    /* The stylesheet shows this in place of the source until the diagram is drawn */
    var loadingLabel = body.getAttribute("data-label-diagram-loading") || "";
    nodes.forEach(function (node) {
      node.setAttribute("data-loading", loadingLabel);
    });
    if (!("IntersectionObserver" in window)) {
      loadMermaid();
      return;
    }
    var observer = new IntersectionObserver(
      function (entries) {
        if (!entries.some(function (entry) { return entry.isIntersecting; })) return;
        observer.disconnect();
        loadMermaid();
      },
      { rootMargin: "600px 0px" }
    );
    nodes.forEach(function (node) {
      observer.observe(node);
    });
  }

  /* ---------------------------------------------------------------------
     KaTeX
     --------------------------------------------------------------------- */
  function renderMath() {
    if (!window.__emptycupMath || typeof window.renderMathInElement !== "function") return;
    var target = document.getElementById("article-body") || document.body;
    window.renderMathInElement(target, {
      delimiters: [
        { left: "$$", right: "$$", display: true },
        { left: "\\[", right: "\\]", display: true },
        { left: "$", right: "$", display: false },
        { left: "\\(", right: "\\)", display: false }
      ],
      throwOnError: false
    });
  }

  enhanceShellCommands();
  startMermaid();
  renderMath();
})();
