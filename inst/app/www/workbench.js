(() => {
  "use strict";
  const $ = (selector, parent = document) => parent.querySelector(selector);
  const $$ = (selector, parent = document) => Array.from(parent.querySelectorAll(selector));
  const mounted = new Set();
  // Copy the complete reading, including collapsed details and limitations.
  document.addEventListener("click", async e => {
    const button = e.target.closest(".insight-copy");
    if (!button) return;
    const card = button.closest(".analysis-insight");
    const lines = $$(".insight-heading h3, .insight-context, .insight-lead, .insight-row, .insight-note", card)
      .map(el => el.matches(".insight-row")
        ? Array.from(el.children, child => child.textContent).join("　")
        : el.textContent);
    try {
      await navigator.clipboard.writeText(lines.join("\n"));
      button.textContent = "已复制";
    } catch {
      const more = $(".insight-more", card);
      if (more) more.open = true;
      const range = document.createRange();
      range.selectNodeContents(card);
      const selection = getSelection();
      selection.removeAllRanges();
      selection.addRange(range);
      button.textContent = "请手动复制";
    }
    setTimeout(() => { button.textContent = "复制解读"; }, 2000);
  });
  // Shiny clears the native file list on completion. Keep its read-only
  // filename field, progress and errors in sync with the upload itself.
  window.jQuery(document).on("shiny:bound", e => {
    if (e.target.id !== "data_hub-file") return;
    const field = e.target.closest(".input-group")?.querySelector("input[readonly]");
    const bar = $("#data_hub-file_progress .progress-bar");
    if (!field || !bar) return;
    new MutationObserver(() => {
      if (bar.textContent !== "Upload complete") return;
      bar.textContent = "文件已上传";
      const count = field.value.match(/^(\d+) files$/);
      if (count) field.value = "已选择 " + count[1] + " 个文件";
    }).observe(bar, {childList:true});
  });
  window.jQuery(document).on("shiny:bound", e => {
    const panel = e.target.parentElement?.closest(".tab-pane > [id^=page_]");
    if (!panel || mounted.has(panel.id) || e.bindingType !== "input") return;
    mounted.add(panel.id);
    setTimeout(() => Shiny.setInputValue("mounted_page", panel.id.substring(5), {priority: "event"}), 0);
  });
  const nav = $$(".wb-rail nav a[data-page]");
  const mainTabs = $$("#main_nav a");
  function route(key) {
    const link = nav.find(a => a.dataset.page === key);
    if (!link) return;
    nav.forEach(a => {
      a.classList.toggle("current", a === link);
      if (a === link) a.setAttribute("aria-current", "page");
      else a.removeAttribute("aria-current");
    });
    $(".wb-topbar h1").textContent = $("span", link).textContent;
    document.body.classList.remove("drawer");
    $(".network-view").classList.remove("expanded");
    if (location.hash !== link.hash) history.pushState(null, "", link.hash);
    window.scrollTo(0, 0);
  }
  function visit(key) {
    const tab = mainTabs.find(a => a.dataset.value === key);
    if (!tab) return;
    if (tab.classList.contains("active")) route(key);
    else tab.click();
  }
  function visitHash() {
    const link = nav.find(a => a.hash === location.hash) || nav[0];
    visit(link.dataset.page);
  }
  window.jQuery("#main_nav").on("shown.bs.tab", e => route(e.target.dataset.value));
  window.addEventListener("popstate", visitHash);
  window.jQuery(document).one("shiny:connected", () => {
    if (location.hash) visitHash();
    else history.replaceState(null, "", "#landing");
  });
  document.addEventListener("click", e => {
    const link = e.target.closest("[data-page]");
    if (link && !e.metaKey && !e.ctrlKey) {
      e.preventDefault();
      visit(link.dataset.page);
    }
  });
  $(".wb-menu").onclick = () => {
    document.body.classList.toggle(matchMedia("(max-width: 940px)").matches ? "drawer" : "collapsed-rail");
  };
  $(".wb-scrim").onclick = () => document.body.classList.remove("drawer");

  const stage = $(".network-stage"), canvas = $("canvas", stage);
  const info = $(".node-tip"), message = $(".network-message");
  const search = $(".network-search"), field = $("input", search);
  const tiles = $$(".layout-tile");
  let network, zoom = 1, dx = 0, dy = 0, node = -1, hover = -1, group = null;
  let drag = null, frame = 0, points = [], thumbnails;
  // Derive screen coordinates once per layout / resize. Node order follows
  // the graph's vertex IDs, even if ggNetView sorted its layout data.
  function place(data, width, height, tiny) {
    const x = data.xy.map(p => p[0]), y = data.xy.map(p => p[1]);
    const xmin = Math.min(...x), xmax = Math.max(...x);
    const ymin = Math.min(...y), ymax = Math.max(...y);
    const extent = Math.min(width, height);
    const scale = Math.min((width - (tiny ? 8 : 66)) / (xmax - xmin || 1),
      (height - (tiny ? 8 : 52)) / (ymax - ymin || 1));
    const maxDegree = Math.max(...data.degree, 1);
    const base = Math.min(tiny ? 0.48 : 1.25, extent / (tiny ? 420 : 465)) *
      Math.min(1, Math.sqrt(400 / x.length));
    return x.map((v, i) => [
      (v - (xmax + xmin) / 2) * scale,
      ((ymax + ymin) / 2 - y[i]) * scale,
      (2.35 + 8.85 * Math.sqrt(data.degree[i] / maxDegree)) * base
    ]);
  }
  function paint(target, data, coords, tiny) {
    const context = target.getContext("2d");
    const w = tiny ? target.width : target.clientWidth;
    const h = tiny ? target.height : target.clientHeight;
    if (!h || !w) return;
    const ratio = tiny ? 1 : Math.min(window.devicePixelRatio || 1, 2);
    if (target.width !== Math.round(w * ratio)) target.width = Math.round(w * ratio);
    if (target.height !== Math.round(h * ratio)) target.height = Math.round(h * ratio);
    context.setTransform(ratio, 0, 0, ratio, 0, 0);
    context.clearRect(0, 0, w, h);
    context.save();
    context.translate(w / 2 + (tiny ? 0 : dx), h / 2 + (tiny ? 0 : dy));
    if (!tiny) context.scale(zoom, zoom);
    const selected = tiny ? -1 : (node >= 0 ? node : hover);
    const filter = !tiny && group !== null;
    const neighbors = new Set([selected]);
    const dark = document.documentElement.dataset.bsTheme === "dark";
    const scale = tiny ? 1 : Math.sqrt(zoom);
    context.lineWidth = (tiny ? 0.88 : 1.28) / scale;
    for (const [a, b] of data.edges) {
      const connected = a === selected || b === selected;
      if (connected) { neighbors.add(a); neighbors.add(b); }
      const same = data.group[a] === data.group[b];
      const vivid = filter ? data.group[a] === group && data.group[b] === group :
        selected === -1 || connected;
      context.globalAlpha = vivid ? (connected ? 0.88 : (tiny ? 0.36 : same ? 0.44 : 0.48)) : 0.045;
      context.strokeStyle = connected ? data.colors[selected] : same ? data.colors[a] : (dark ? "#c2afc7" : "#baa8bd");
      const [x, y] = coords[a], [u, v, radius] = coords[b];
      context.beginPath();
      context.moveTo(x, y);
      context.lineTo(u, v);
      if (!tiny && data.directed) {
        const theta = Math.atan2(v - y, u - x);
        const apexX = u - radius * Math.cos(theta), apexY = v - radius * Math.sin(theta);
        for (const delta of [-0.52, 0.52]) {
          context.moveTo(apexX, apexY);
          context.lineTo(apexX - 5 * Math.cos(theta + delta), apexY - 5 * Math.sin(theta + delta));
        }
      }
      context.stroke();
    }
    coords.forEach(([x, y, r], i) => {
      context.globalAlpha = (filter ? data.group[i] === group : selected < 0 || neighbors.has(i)) ? 1 : 0.12;
      context.beginPath();
      context.arc(x, y, r, 0, Math.PI * 2);
      context.fillStyle = data.colors[i];
      context.fill();
      context.lineWidth = (tiny ? 0.5 : 1.15) / scale;
      context.strokeStyle = dark ? "#2a202e" : "#fff";
      context.stroke();
      if (selected === i) {
        context.beginPath();
        context.arc(x, y, r + 3, 0, Math.PI * 2);
        context.strokeStyle = data.colors[i];
        context.stroke();
      }
    });
    context.restore();
    if (tiny) return;
    $(".zoom-value").textContent = Math.round(zoom * 100) + "%";
    const tip = hover >= 0 ? hover : node;
    info.hidden = tip < 0;
    if (tip >= 0) {
      const [x, y] = coords[tip];
      info.textContent = data.id[tip] + "  ·  度 " + data.degree[tip] + "  ·  模块 " + data.group[tip];
      info.style.left = Math.max(6, Math.min(w - info.offsetWidth - 6, x * zoom + dx + w / 2 + 12)) + "px";
      info.style.top = Math.max(6, Math.min(h - info.offsetHeight - 6, y * zoom + dy + h / 2 - 40)) + "px";
    }
  }
  function redraw(resize = false) {
    if (!network || !canvas.clientWidth) return;
    if (resize) points = place(network, canvas.clientWidth, canvas.clientHeight, false);
    if (!frame) frame = requestAnimationFrame(() => {
      frame = 0;
      if (network) paint(canvas, network, points, false);
    });
  }
  function drawTiles() {
    if (!thumbnails) return;
    tiles.forEach(tile => {
      const c = $("canvas", tile);
      const data = {...thumbnails.network, xy: thumbnails.positions[tile.dataset.layout]};
      paint(c, data, place(data, c.width, c.height, true), true);
    });
  }
  function reset() {
    group = null;
    node = hover = -1;
    zoom = 1;
    dx = dy = 0;
    field.value = "";
    $$("[data-group]").forEach(el => el.classList.remove("chosen"));
    redraw(true);
  }
  function showMessage(text) {
    message.textContent = text;
    message.hidden = !text;
  }
  Shiny.addCustomMessageHandler("network-preview", data => {
    showMessage(data.message || "");
    canvas.hidden = !!data.message;
    info.hidden = true;
    network = data.message ? null : data;
    if (network) {
      tiles.forEach(el => {
        const chosen = el.dataset.layout === data.layout;
        el.setAttribute("aria-pressed", chosen);
        if (chosen) $(".layout-name").textContent = el.textContent + "布局";
      });
      reset();
    }
  });
  Shiny.addCustomMessageHandler("network-thumbnails", data => {
    thumbnails = data;
    drawTiles();
  });
  const resizer = new ResizeObserver(() => redraw(true));
  resizer.observe(canvas);
  new MutationObserver(() => {drawTiles(); redraw();}).observe(document.documentElement, {
    attributes: true, attributeFilter: ["data-bs-theme"]
  });
  function zoomAt(factor, x = 0, y = 0) {
    const next = Math.max(0.35, Math.min(8, zoom * factor));
    dx = x - (x - dx) * next / zoom;
    dy = y - (y - dy) * next / zoom;
    zoom = next;
    redraw();
  }
  function nearest(x, y) {
    let min = Infinity, hit = -1;
    points.forEach(([u, v, r], i) => {
      const distance = Math.hypot(x - dx - u * zoom, y - dy - v * zoom);
      if (distance <= r * zoom + 4 && distance < min) { hit = i; min = distance; }
    });
    return hit;
  }
  function local(e) {
    return [e.offsetX - canvas.clientWidth / 2, e.offsetY - canvas.clientHeight / 2];
  }
  canvas.onwheel = e => {
    e.preventDefault();
    zoomAt(Math.exp(-e.deltaY * 0.0015), ...local(e));
  };
  canvas.onpointerdown = e => {
    canvas.setPointerCapture(e.pointerId);
    drag = [e.clientX, e.clientY, dx, dy];
  };
  canvas.onpointermove = e => {
    if (drag) {
      dx = drag[2] + e.clientX - drag[0];
      dy = drag[3] + e.clientY - drag[1];
      hover = -1;
      redraw();
    } else {
      const next = nearest(...local(e));
      if (next !== hover) {
        hover = next;
        canvas.style.cursor = hover >= 0 ? "pointer" : "grab";
        redraw();
      }
    }
  };
  canvas.onpointerleave = () => {hover = -1; redraw();};
  canvas.onpointercancel = () => {drag = null;};
  canvas.onpointerup = e => {
    if (drag && Math.hypot(e.clientX - drag[0], e.clientY - drag[1]) < 4) {
      group = null;
      $$("[data-group]").forEach(el => el.classList.remove("chosen"));
      const index = nearest(...local(e));
      node = node === index ? -1 : index;
      hover = -1;
      redraw();
    }
    drag = null;
  };
  field.oninput = () => field.setCustomValidity("");
  field.onkeydown = e => {
    if (e.key !== "Enter" || !network) return;
    const query = field.value.trim().toLowerCase();
    let index = network.id.findIndex(id => id.toLowerCase() === query);
    if (index < 0) index = network.id.findIndex(id => id.toLowerCase().includes(query));
    if (index < 0) {
      field.setCustomValidity("未找到该节点");
      field.reportValidity();
      return;
    }
    reset();
    node = index;
    field.value = network.id[index];
    dx = -points[node][0]; dy = -points[node][1];
    redraw();
  };
  $(".workbench").addEventListener("click", e => {
    const btn = e.target.closest("button");
    if (!btn) return;
    if (btn.dataset.layout && network?.layout !== btn.dataset.layout) {
      // Keep the last explanation visible when Shiny ignores a repeat
      // selection on an oversized graph or an unsupported layout.
      if (network) showMessage("正在计算布局…");
      Shiny.setInputValue("landing-layout", btn.dataset.layout, {priority: "event"});
    }
    if (btn.dataset.group && network) {
      group = group === btn.dataset.group ? null : btn.dataset.group;
      node = hover = -1;
      $$("[data-group]").forEach(el => el.classList.toggle("chosen", el.dataset.group === group));
      redraw();
    }
    switch (btn.dataset.action) {
      case "search":
        search.hidden = !search.hidden;
        if (!search.hidden) field.focus();
        break;
      case "expand": $(".network-view").classList.toggle("expanded"); break;
      case "prev": case "next":
        $(".layout-list").scrollBy({left: (btn.dataset.action === "next" ? 1 : -1) * $(".layout-list").clientWidth * 0.85, behavior: "smooth"});
        break;
      case "plus": zoomAt(1.25); break;
      case "minus": zoomAt(0.8); break;
      case "reset": reset(); break;
    }
  });
  // On small screens the figure sits below the controls.
  document.addEventListener("click", e => {
    if (matchMedia("(max-width:780px)").matches &&
        e.target.closest("#visual_lab-preview, #visual_lab-draw, #visual_lab-fa_example")) {
      $(".visual-lab-preview-card")?.scrollIntoView({block: "start"});
    }
  });
  document.addEventListener("keydown", e => {
    if (e.key !== "Escape") return;
    if (!search.hidden) search.hidden = true;
    else $(".network-view").classList.remove("expanded");
    document.body.classList.remove("drawer");
  });
})();

// Keep atlas browsing local. A frame change never invokes a layout engine.
(() => {
  window.jQuery(document).on("shiny:value", event => {
    if (event.name !== "visual_lab-atlas" || !event.value) return;
    const layout = document.getElementById("visual_lab-layout").value;
    document.querySelectorAll("[data-atlas-id]").forEach(tile => {
      const selected = tile.dataset.atlasId === layout;
      tile.setAttribute("aria-pressed", String(selected));
      if (!selected || !tile.offsetWidth) return;
      const scroller = tile.closest(".atlas-index");
      const bounds = scroller.getBoundingClientRect(), rect = tile.getBoundingClientRect();
      if (rect.top < bounds.top || rect.bottom > bounds.bottom)
        scroller.scrollTop += rect.top - bounds.top - 25;
    });
  });
  const stepSelector = ".atlas-step";
  const select = button => {
    const panel = button.closest(".layout-atlas");
    const steps = Array.from(panel.querySelectorAll(stepSelector));
    const index = steps.indexOf(button);
    steps.forEach(step => step.setAttribute("aria-pressed", String(step === button)));
    const image = panel.querySelector(".atlas-main");
    image.style.setProperty("--frame", button.firstElementChild.style.getPropertyValue("--frame"));
    image.setAttribute("aria-label", panel.dataset.layoutId + " " + button.querySelector("strong").textContent);
    panel.querySelectorAll(".atlas-caption").forEach((label, i) => label.hidden = i !== index);
  };
  document.addEventListener("keydown", event => {
    const button = event.target.closest(stepSelector);
    if (!button) return;
    const direction = {ArrowUp: -1, ArrowLeft: -1, ArrowDown: 1, ArrowRight: 1}[event.key];
    if (!direction) return;
    event.preventDefault();
    const next = direction > 0 ? button.nextElementSibling : button.previousElementSibling;
    if (next) { select(next); next.focus(); }
  });
  document.addEventListener("click", event => {
    const tile = event.target.closest("[data-atlas-id]");
    if (tile) return document.getElementById("visual_lab-layout").selectize.setValue(tile.dataset.atlasId);
    const button = event.target.closest(".layout-atlas button");
    if (!button) return;
    if (button.matches(stepSelector)) return select(button);
    const panel = button.closest(".layout-atlas");
    const active = panel.querySelector(".atlas-step[aria-pressed=true]");
    Shiny.setInputValue("visual_lab-atlas_apply", {
      step: Number(active.dataset.step), key: panel.dataset.source,
      layout: panel.dataset.layoutId, target: button.dataset.apply
    }, {priority: "event"});
    if (matchMedia("(max-width:780px)").matches)
      panel.closest(".visual-lab-preview-card").scrollIntoView({block: "start"});
  });
})();
