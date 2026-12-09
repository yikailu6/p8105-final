(() => {
  const title = document.querySelector(".toc-content > #header");
  const contents = document.querySelector("#TOC");
  if (!title || !contents) return;

  const sidebar = contents.parentElement;
  const codeMenu = title.querySelector(":scope > .btn-group");
  const narrow = window.matchMedia("(max-width: 767px)");
  contents.setAttribute("role", "navigation");
  contents.setAttribute("aria-label", "Report contents");

  function arrangeReport() {
    if (narrow.matches) {
      if (codeMenu) title.append(codeMenu);
      title.after(contents);
      sidebar.hidden = true;
    } else {
      if (codeMenu) title.prepend(codeMenu);
      sidebar.append(contents);
      sidebar.hidden = false;
    }
  }

  narrow.addEventListener("change", arrangeReport);
  arrangeReport();
})();
