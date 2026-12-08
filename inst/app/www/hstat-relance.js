// Actualisation automatique : un reglage change dans la boite d'une analyse
// deja lancee relance cette analyse.
(function () {
  "use strict";
  var CLE = "hstat-relance";
  var DELAI = 800;
  var noms = window.HSTAT_RELANCE || [];
  var motif = noms.length ?
    new RegExp("^(?:[A-Za-z0-9_]+-)?(?:" + noms.join("|") + ")$") : null;
  var armes = new Map();      // portee -> identifiant du dernier bouton clique
  var minuteurs = new Map();  // portee -> minuteur en attente
  var dernierGeste = 0;       // dernier clic, frappe ou toucher
  var boiteGeste = null;      // boite ou il a eu lieu (null : liste deroulante)
  var derniereRelance = 0;

  function lire() { try { return window.localStorage.getItem(CLE); } catch (e) { return null; } }
  function ecrire(v) { try { window.localStorage.setItem(CLE, v); } catch (e) {} }
  var actif = lire() !== "non";

  function estBouton(id) { return !!(motif && id && motif.test(id)); }
  function portee(el) {
    return el.closest(".box") || el.closest(".tab-pane");
  }

  // Un geste de l'utilisateur, et non une mise a jour envoyee par le serveur.
  // Les listes et calendriers poses hors de la boite ne disent pas laquelle.
  var POPUPS = ".selectize-dropdown, .datepicker, .dropdown-menu";
  ["mousedown", "keydown", "touchstart", "input"].forEach(function (t) {
    document.addEventListener(t, function (ev) {
      var c = ev.target && ev.target.closest ? ev.target : null;
      if (c && c.closest(POPUPS) && !portee(c)) boiteGeste = "popup";
      else boiteGeste = c ? portee(c) : null;
      dernierGeste = Date.now();
    }, true);
  });

  document.addEventListener("click", function (ev) {
    var b = ev.target && ev.target.closest && ev.target.closest("button, a.action-button");
    if (!b || !estBouton(b.id)) return;
    var p = portee(b);
    // Un bouton peut designer celui a relancer (un modele seul -> la comparaison)
    if (p) armes.set(p, b.getAttribute("data-hstat-relance-cible") || b.id);
    derniereRelance = Date.now();
  }, true);

  // Un onglet change ce qu'on regarde, pas ce qu'on calcule
  function exclu(el) {
    return !el || !el.closest || el.type === "file" ||
      !!el.closest(".action-button, .shiny-download-link, .nav, .shiny-tab-input");
  }

  function relancer(p) {
    minuteurs.delete(p);
    var id = armes.get(p);
    var b = id && document.getElementById(id);
    if (!b || b.disabled) return;
    if (document.documentElement.classList.contains("shiny-busy")) {
      minuteurs.set(p, setTimeout(function () { relancer(p); }, 300));
      return;
    }
    derniereRelance = Date.now();
    b.classList.add("hstat-relance-flash");
    setTimeout(function () { b.classList.remove("hstat-relance-flash"); }, 900);
    b.click();
  }

  $(document).on("shiny:inputchanged", function (ev) {
    // Les mises a jour du serveur qui suivent un calcul ne relancent rien
    if (!actif || !motif || dernierGeste <= derniereRelance) return;
    var el = ev.el || document.getElementById(ev.name);
    if (!el || exclu(el)) return;
    var p = portee(el);
    if (!p || !armes.has(p)) return;
    if (boiteGeste !== p && boiteGeste !== "popup") return;
    clearTimeout(minuteurs.get(p));
    minuteurs.set(p, setTimeout(function () { relancer(p); }, DELAI));
  });

  function afficher() {
    var s = document.getElementById("hstatRelance");
    if (!s) return;
    s.classList.toggle("active", actif);
    s.setAttribute("aria-pressed", actif ? "true" : "false");
  }
  function basculer() { actif = !actif; ecrire(actif ? "oui" : "non"); afficher(); }

  $(document).on("click", "#hstatRelance", basculer);
  $(document).on("keydown", "#hstatRelance", function (ev) {
    if (ev.key === "Enter" || ev.key === " ") { ev.preventDefault(); basculer(); }
  });
  $(afficher);
})();
