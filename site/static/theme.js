// The theme switch in the top bar, as on haskell-miso.org: light or dark,
// kept in localStorage (miso.theme), which the script in <head> reads.
for (const button of document.querySelectorAll(".theme-toggle")) {
  button.addEventListener("click", () => {
    const html = document.documentElement;
    const theme = html.getAttribute("data-theme") === "dark" ? "light" : "dark";
    html.setAttribute("data-theme", theme);
    try {
      localStorage.setItem("miso.theme", theme);
    } catch {}
  });
}
