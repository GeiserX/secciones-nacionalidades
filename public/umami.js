// Only the public website reports visits. The native apps load these files locally.
if (window.location.hostname === "nacionalidades.geiser.cloud") {
  const script = document.createElement("script");
  script.src = "https://umami.geiser.cloud/script.js";
  script.dataset.websiteId = "443a29dc-372b-49ce-9ebe-5a89508ce239";
  script.dataset.excludeSearch = "true";
  script.dataset.excludeHash = "true";
  document.head.append(script);
}
