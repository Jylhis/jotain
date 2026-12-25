// Starlight `head` entries for the design system. The tokens flip their dark
// palette on [data-mode="dark"], but Starlight toggles [data-theme]. Mirror
// one onto the other so dark mode swaps the Roast values.
export const designHead = [
  {
    tag: "script",
    content:
      "(function(){var d=document.documentElement;" +
      "function s(){d.dataset.mode=d.dataset.theme==='dark'?'dark':'light';}" +
      "s();new MutationObserver(s).observe(d,{attributeFilter:['data-theme']});})();",
  },
];
