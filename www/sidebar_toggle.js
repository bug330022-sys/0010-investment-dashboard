(() => {
  const sidebar = document.getElementById("main_tabs");
  if (!sidebar) return;

  const toggle = document.createElement("button");
  toggle.type = "button";
  toggle.className = "study-sidebar-toggle";
  toggle.setAttribute("aria-controls", sidebar.id);
  toggle.setAttribute("aria-expanded", "true");
  toggle.setAttribute("aria-label", "收起導覽");
  document.body.appendChild(toggle);

  toggle.addEventListener("click", () => {
    const collapsed = document.body.classList.toggle("study-sidebar-collapsed");
    toggle.setAttribute("aria-expanded", String(!collapsed));
    toggle.setAttribute("aria-label", collapsed ? "展開導覽" : "收起導覽");
    requestAnimationFrame(() => window.dispatchEvent(new Event("resize")));
  });
})();
