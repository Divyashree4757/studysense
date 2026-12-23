// =====================================================================
// www/js/script.js  -  Small client-side helpers
// =====================================================================

// Press Enter in the login password box to submit the form
$(document).on("keyup", "#auth-password, #auth-email", function (e) {
  if (e.key === "Enter") $("#auth-login_btn").click();
});

// Smooth scrolling for landing-page anchor links
$(document).on("click", ".landing-nav a[href^='#']", function (e) {
  e.preventDefault();
  const target = document.querySelector(this.getAttribute("href"));
  if (target) target.scrollIntoView({ behavior: "smooth" });
});

// Resize Plotly charts when a tab becomes visible (prevents squashed charts)
$(document).on("shown.bs.tab", function () {
  setTimeout(function () { window.dispatchEvent(new Event("resize")); }, 150);
});
