(() => {
  const toc = document.querySelector(".toc");
  const toggle = toc.querySelector("button");
  const list = toc.querySelector("ol");
  const links = [...list.querySelectorAll("a")];
  const headings = links.map(link => {
    // Verso の base はサイトのルートを指す。クエリ付きでも同じ記事内で移動する。
    link.href = location.href.split("#")[0] + link.hash;
    return document.getElementById(decodeURIComponent(link.hash.slice(1)));
  });
  let current;

  // ページのスクロール位置を変えずに、長い目次の中で現在地を表示する。
  function revealCurrent() {
    if (!list.clientHeight) return;
    const item = current.getBoundingClientRect();
    const box = list.getBoundingClientRect();
    if (item.top < box.top) list.scrollTop += item.top - box.top;
    else if (item.bottom > box.bottom) list.scrollTop += item.bottom - box.bottom;
  }

  function currentLink() {
    const margin = parseFloat(getComputedStyle(headings[1]).scrollMarginTop);
    if (scrollY + innerHeight >= document.documentElement.scrollHeight - 1) {
      // 末尾では複数の見出しが同じ位置までしかスクロールできない。
      const target = links.findIndex(link => link.hash === location.hash);
      if (target >= 0 && headings[target].getBoundingClientRect().top >= margin - 1) {
        return links[target];
      }
      if (scrollY > 0) return links.at(-1);
    }
    const index = headings.findLastIndex(heading => heading.getBoundingClientRect().top <= margin + 1);
    return links[Math.max(0, index)];
  }

  function updateCurrent() {
    const link = currentLink();
    if (link === current) return;
    current?.removeAttribute("aria-current");
    current = link;
    current.setAttribute("aria-current", "location");
    revealCurrent();
  }

  const isOpen = () => toggle.getAttribute("aria-expanded") === "true";
  function setOpen(open) {
    if (open === isOpen()) return;
    toggle.setAttribute("aria-expanded", String(open));
    toggle.setAttribute("aria-label", open ? "目次を閉じる" : "目次を開く");
    if (open) revealCurrent();
  }

  toc.classList.add("interactive");
  toggle.addEventListener("click", () => setOpen(!isOpen()));
  document.addEventListener("click", event => {
    if (!toc.contains(event.target) || event.target.closest("a")) setOpen(false);
  });
  document.addEventListener("focusin", event => {
    if (!toc.contains(event.target)) setOpen(false);
  });
  document.addEventListener("keydown", event => {
    if (event.key === "Escape" && isOpen()) {
      setOpen(false);
      toggle.focus();
    }
  });
  window.addEventListener("scroll", updateCurrent, { passive: true });
  window.addEventListener("resize", () => {
    if (!toggle.offsetWidth) setOpen(false);
    updateCurrent();
    revealCurrent();
  });
  window.addEventListener("pageshow", updateCurrent);
  window.addEventListener("hashchange", updateCurrent);
  updateCurrent();
})();
