// HStat — interface : thème mémorisé, recherche d'un module (Ctrl K),
// liens vers un onglet, îlots clairs lisibles en thème sombre, blancs adoucis en clair.
(function () {
  "use strict";
  var CLE_THEME = "hstat-theme";

  function lire(cle) { try { return window.localStorage.getItem(cle); } catch (e) { return null; } }
  function ecrire(cle, v) { try { window.localStorage.setItem(cle, v); } catch (e) {} }

  // THÈME : clair par défaut, le choix est retenu d'une visite à l'autre.
  function appliquerTheme(t) {
    var sombre = t === "dark";
    document.body.classList.toggle("hstat-dark", sombre);
    document.body.classList.toggle("hstat-light", !sombre);
    var c = document.getElementById("hstatThemeLight");
    var s = document.getElementById("hstatThemeDark");
    if (c) { c.classList.toggle("active", !sombre); c.setAttribute("aria-pressed", String(!sombre)); }
    if (s) { s.classList.toggle("active", sombre); s.setAttribute("aria-pressed", String(sombre)); }
    marquerIlots(document.body);
  }
  window.hstatSetTheme = function (t) { ecrire(CLE_THEME, t); appliquerTheme(t); };

  // ÎLOTS CLAIRS : un fond clair posé en ligne dans un module garde un texte sombre.
  function luminance(rgb) {
    var m = /rgba?\((\d+),\s*(\d+),\s*(\d+)(?:,\s*([\d.]+))?/.exec(rgb || "");
    if (!m) return -1;
    if (m[4] !== undefined && parseFloat(m[4]) < 0.5) return -1;
    var f = function (v) { v = v / 255; return v <= 0.03928 ? v / 12.92 : Math.pow((v + 0.055) / 1.055, 2.4); };
    return 0.2126 * f(+m[1]) + 0.7152 * f(+m[2]) + 0.0722 * f(+m[3]);
  }
  // En thème clair, un blanc posé en ligne prend le fond des cartes (hstat-ilot-blanc) et une
  // teinte plus claire que les cartes est assombrie, couleur gardée (hstat-ilot-teinte).
  function luminanceEnLigne(el) {
    var c = el.style ? el.style.backgroundColor : "";
    if (!c) return -1;
    return /^white$/i.test(c) ? 1 : luminance(c);
  }
  function marquerUn(el) {
    if (document.body.classList.contains("hstat-dark")) {
      if (!el.classList.contains("hstat-ilot-clair") &&
          luminance(window.getComputedStyle(el).backgroundColor) > 0.6) el.classList.add("hstat-ilot-clair");
    } else if (!el.classList.contains("hstat-ilot-blanc") && !el.classList.contains("hstat-ilot-teinte")) {
      var l = luminanceEnLigne(el);
      if (l > 0.94) el.classList.add("hstat-ilot-blanc");
      else if (l > 0.86) el.classList.add("hstat-ilot-teinte");
    }
  }
  function marquerIlots(racine) {
    if (!racine.querySelectorAll) return;
    var els = racine.querySelectorAll("[style*='background']");
    for (var i = 0; i < els.length; i++) marquerUn(els[i]);
  }

  // ALLER À UN ONGLET : <a data-hstat-aller="tests"> clique l'entrée du menu.
  function allerA(onglet) {
    if (!window.jQuery) return;
    var cible = String(onglet);
    var $a = jQuery(".sidebar-menu a[data-value]").filter(function () {
      return this.getAttribute("data-value") === cible;
    });
    if ($a.length) { $a.trigger("click"); window.scrollTo(0, 0); }
  }
  window.hstatAller = allerA;

  // RECHERCHE D'UN MODULE : les entrées du menu, sans accents ni casse.
  function plier(s) {
    return String(s || "").toLowerCase().normalize("NFD").replace(/[̀-ͯ]/g, "").trim();
  }
  function entrees() {
    var res = [], section = "";
    jQuery(".sidebar-menu > li").each(function () {
      var $li = jQuery(this);
      if ($li.hasClass("header")) { section = $li.text().replace(/\s+/g, " ").trim(); return; }
      var $a = $li.children("a[data-value]");
      if (!$a.length) return;
      res.push({ onglet: $a.attr("data-value"), nom: $a.text().replace(/\s+/g, " ").trim(), section: section });
    });
    return res;
  }

  function initRecherche() {
    var champ = document.getElementById("hstatRecherche");
    var liste = document.getElementById("hstatRechercheListe");
    if (!champ || !liste) return;
    var resultats = [], actif = 0;

    function rendre() {
      var q = plier(champ.value);
      resultats = entrees().filter(function (e) {
        return !q || plier(e.nom).indexOf(q) >= 0 || plier(e.section).indexOf(q) >= 0 ||
               plier(e.onglet).indexOf(q) >= 0;
      });
      actif = 0;
      liste.innerHTML = "";
      if (!resultats.length) {
        var vide = document.createElement("li");
        vide.className = "hstat-recherche-rien";
        var rien = document.getElementById("hstatRechercheRien");
        vide.textContent = rien ? rien.textContent : "";
        liste.appendChild(vide);
      }
      resultats.forEach(function (e, i) {
        var li = document.createElement("li");
        li.setAttribute("role", "option");
        li.id = "hstatRechercheOpt" + i;
        var b = document.createElement("span"); b.textContent = e.nom;
        var s = document.createElement("small"); s.textContent = e.section;
        li.appendChild(b); li.appendChild(s);
        li.addEventListener("mousedown", function (ev) { ev.preventDefault(); choisir(i); });
        liste.appendChild(li);
      });
      surligner();
      liste.hidden = false;
      champ.setAttribute("aria-expanded", "true");
    }
    function surligner() {
      var lis = liste.querySelectorAll("li[role=option]");
      for (var i = 0; i < lis.length; i++) lis[i].classList.toggle("hstat-actif", i === actif);
      if (lis[actif]) { champ.setAttribute("aria-activedescendant", lis[actif].id); lis[actif].scrollIntoView({ block: "nearest" }); }
    }
    function fermer() { liste.hidden = true; champ.setAttribute("aria-expanded", "false"); }
    function choisir(i) {
      var e = resultats[i];
      if (!e) return;
      champ.value = ""; fermer(); champ.blur();
      allerA(e.onglet);
    }
    champ.addEventListener("focus", rendre);
    champ.addEventListener("input", rendre);
    champ.addEventListener("blur", function () { setTimeout(fermer, 120); });
    champ.addEventListener("keydown", function (ev) {
      if (ev.key === "ArrowDown") { ev.preventDefault(); actif = Math.min(actif + 1, resultats.length - 1); surligner(); }
      else if (ev.key === "ArrowUp") { ev.preventDefault(); actif = Math.max(actif - 1, 0); surligner(); }
      else if (ev.key === "Enter") { ev.preventDefault(); choisir(actif); }
      else if (ev.key === "Escape") { champ.value = ""; fermer(); champ.blur(); }
    });
    // Ctrl K (Cmd K sous macOS) place le curseur dans la recherche.
    document.addEventListener("keydown", function (ev) {
      if ((ev.ctrlKey || ev.metaKey) && (ev.key === "k" || ev.key === "K")) {
        ev.preventDefault(); champ.focus(); champ.select();
      }
    });
  }

  function init() {
    appliquerTheme(lire(CLE_THEME) === "dark" ? "dark" : "light");
    var c = document.getElementById("hstatThemeLight");
    var s = document.getElementById("hstatThemeDark");
    if (c) c.addEventListener("click", function () { window.hstatSetTheme("light"); });
    if (s) s.addEventListener("click", function () { window.hstatSetTheme("dark"); });
    initRecherche();
    // Les segments des bascules se pilotent aussi au clavier.
    document.addEventListener("keydown", function (ev) {
      var t = ev.target;
      if ((ev.key === "Enter" || ev.key === " ") && t && t.classList && t.classList.contains("seg")) {
        ev.preventDefault(); t.click();
      }
    });
    if (window.jQuery) {
      jQuery(document).on("click", "[data-hstat-aller]", function (ev) {
        ev.preventDefault();
        allerA(jQuery(this).attr("data-hstat-aller"));
      });
    }
    if (window.MutationObserver) {
      new MutationObserver(function (muts) {
        for (var i = 0; i < muts.length; i++) {
          var n = muts[i].addedNodes;
          for (var j = 0; j < n.length; j++) {
            if (n[j].nodeType !== 1) continue;
            if (n[j].hasAttribute && n[j].hasAttribute("style")) marquerUn(n[j]);
            marquerIlots(n[j]);
          }
        }
      }).observe(document.body, { childList: true, subtree: true });
    }
  }

  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", init);
  else init();
})();
