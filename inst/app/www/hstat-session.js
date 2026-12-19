// HStat - persistance de la session
// Le probleme : quand l'ordinateur se verrouille ou se met en veille, le
// navigateur suspend ses connexions.

(function () {
  "use strict";

  var ID_BANDEAU   = "hstat-bandeau-session";
  var DELAIS       = [1000, 2000, 4000, 8000, 15000, 30000]; // recul progressif
  var PING_MS      = 25000;

  var ECHECS_ABANDON = 12; // essais visibles avant de rendre la fenetre a RStudio

  var essai        = 0;
  var echecs       = 0;
  var minuterie    = null;
  var deconnecte   = false;
  var travailEnCours = false;

  // fenetre Shiny de RStudio
  // A chaque coupure du websocket, Shiny envoie « disconnected » a la fenetre
  // parente, et RStudio ferme alors sa fenetre Shiny (ou vide le volet Viewer) :
  // la mise en veille fermait l'application avant toute reprise. Le message est
  // retenu tant que la reprise est possible.
  function retenirNotification() {
    var app = window.Shiny && Shiny.shinyapp;
    if (!app) return false;
    if (!app.__hstatNotifRetenue) {
      app.$notifyDisconnected = function () { /* differe : voir abandonner() */ };
      app.__hstatNotifRetenue = true;
    }
    return true;
  }
  if (!retenirNotification()) {
    var attenteApp = setInterval(function () {
      if (retenirNotification()) clearInterval(attenteApp);
    }, 100);
  }

  // Le serveur ne repond plus apres de nombreux essais page visible : l'application
  // a ete arretee. RStudio peut alors fermer sa fenetre, comme avant.
  function abandonner() {
    try {
      if (window.parent && window.parent !== window)
        window.parent.postMessage("disconnected", "*");
    } catch (e) { /* sans consequence */ }
  }

  // bandeau
  function bandeau() {
    var d = document.getElementById(ID_BANDEAU);
    if (d) return d;
    d = document.createElement("div");
    d.id = ID_BANDEAU;
    d.setAttribute("role", "status");
    d.setAttribute("aria-live", "polite");
    d.style.cssText = [
      "position:fixed", "left:0", "right:0", "top:0", "z-index:100000",
      "display:none", "padding:12px 18px", "font-size:14px",
      "font-family:inherit", "color:#fff", "background:#b9770e",
      "box-shadow:0 2px 10px rgba(0,0,0,.25)", "text-align:center"
    ].join(";");
    document.body.appendChild(d);
    return d;
  }

  function afficher(html, couleur) {
    var d = bandeau();
    d.style.background = couleur;
    d.innerHTML = html;
    d.style.display = "block";
    var b = d.querySelector("[data-hstat-action='reconnecter']");
    if (b) b.onclick = function () { essai = 0; reconnecter(); };
  }

  function masquer() {
    var d = document.getElementById(ID_BANDEAU);
    if (d) d.style.display = "none";
  }

  function boutonHtml(libelle) {
    return "<button data-hstat-action='reconnecter' style=\"margin-left:14px;" +
           "padding:3px 12px;border:1px solid rgba(255,255,255,.7);" +
           "border-radius:4px;background:rgba(255,255,255,.15);color:#fff;" +
           "cursor:pointer;font-size:13px;\">" + libelle + "</button>";
  }

  // reconnexion
  function reconnecter() {
    if (!deconnecte) return;
    if (minuterie) { clearTimeout(minuterie); minuterie = null; }

    var delai = DELAIS[Math.min(essai, DELAIS.length - 1)];
    essai += 1;
    // Seuls comptent les essais faits page visible : pendant la veille, les
    // minuteries sont suspendues et le serveur, lui, attend.
    if (!document.hidden) echecs += 1;
    if (echecs === ECHECS_ABANDON) abandonner();

    afficher("<b>Connexion interrompue</b> &mdash; l'application est toujours " +
             "ouverte, votre travail n'est pas perdu. Tentative de reprise en " +
             "cours (essai " + essai + ")." + boutonHtml("Reprendre maintenant"),
             "#b9770e");

    try {
      // Shiny sait reprendre la session laissee ouverte cote serveur.
      if (window.Shiny && Shiny.shinyapp &&
          typeof Shiny.shinyapp.reconnect === "function") {
        Shiny.shinyapp.reconnect();
      }
    } catch (e) { /* la tentative suivante s'en chargera */ }

    minuterie = setTimeout(function () {
      if (deconnecte) reconnecter();
    }, delai);
  }

  // evenements
  // Les evenements de Shiny (shiny:disconnected, shiny:connected) sont emis par
  // jQuery, PAS par le DOM natif : `document.addEventListener` ne les voit
  // jamais.
  function surEvenementShiny(nom, fn) {
    if (window.jQuery) window.jQuery(document).on(nom, fn);
    else document.addEventListener(nom, fn);
  }

  surEvenementShiny("shiny:disconnected", function () {
    deconnecte = true;
    essai = 0;
    reconnecter();
  });

  surEvenementShiny("shiny:connected", function () {
    retenirNotification();
    var reprise = deconnecte;
    deconnecte = false;
    essai = 0;
    echecs = 0;
    if (minuterie) { clearTimeout(minuterie); minuterie = null; }
    if (!reprise) { masquer(); return; }
    afficher("<b>Connexion retablie.</b> Vous pouvez reprendre votre travail.",
             "#1e8449");
    setTimeout(masquer, 5000);
  });

  // Le cas qui motive tout ce fichier : au deverrouillage de l'ordinateur, la
  // page redevient visible.
  document.addEventListener("visibilitychange", function () {
    if (!document.hidden && deconnecte) { essai = 0; reconnecter(); }
  });
  window.addEventListener("focus", function () {
    if (deconnecte) { essai = 0; reconnecter(); }
  });
  window.addEventListener("online", function () {
    if (deconnecte) { essai = 0; reconnecter(); }
  });

  // cle de session
  // La reprise de Shiny ouvre une session serveur NEUVE : sans rien d'autre, la
  // page se reconnecte VIDE.
  var CLE_STOCKAGE = "hstat-session-cle";
  var cleMemoire = null;

  function tirerCle() {
    var octets = new Uint8Array(16);
    window.crypto.getRandomValues(octets);
    var h = "";
    for (var i = 0; i < octets.length; i++) {
      h += ("0" + octets[i].toString(16)).slice(-2);
    }
    return h;
  }

  function cleSession() {
    try {
      var c = window.sessionStorage.getItem(CLE_STOCKAGE);
      if (c && /^[A-Za-z0-9_-]{32,64}$/.test(c)) return c;
      c = tirerCle();
      window.sessionStorage.setItem(CLE_STOCKAGE, c);
      return c;
    } catch (e) {
      if (!cleMemoire) cleMemoire = tirerCle();
      return cleMemoire;
    }
  }

  // `shiny:sessioninitialized`, pas `shiny:connected` : au second, l'entree
  // n'est pas encore acceptee.
  surEvenementShiny("shiny:sessioninitialized", function () {
    try {
      if (window.Shiny && Shiny.setInputValue && window.crypto) {
        Shiny.setInputValue("hstat_session_cle", cleSession());
      }
    } catch (e) { /* sans cle, la session reste simplement non gardee */ }
  });

  // maintien
  setInterval(function () {
    try {
      if (window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected &&
          Shiny.shinyapp.isConnected() && Shiny.setInputValue) {
        // priority:"event" : la valeur n'est pas conservee et ne redeclenche
        // aucun observateur en aval.
        Shiny.setInputValue("hstat_keepalive", Date.now(), { priority: "event" });
      }
    } catch (e) { /* sans consequence */ }
  }, PING_MS);

  // garde-fou a la fermeture
  // Ce fichier est charge dans l'en-tete, donc parfois AVANT que Shiny ne soit
  // pret : `Shiny.addCustomMessageHandler` n'existe pas encore et le
  // gestionnaire serait perdu en silence — le garde-fou ne s'armait jamais.
  function brancherMessage() {
    if (!(window.Shiny && Shiny.addCustomMessageHandler)) return false;
    Shiny.addCustomMessageHandler("hstat_travail", function (m) {
      travailEnCours = !!(m && m.actif);
    });
    return true;
  }
  if (!brancherMessage()) {
    var attente = setInterval(function () {
      if (brancherMessage()) clearInterval(attente);
    }, 200);
  }

  window.addEventListener("beforeunload", function (e) {
    if (!travailEnCours) return undefined;
    // Les navigateurs imposent leur propre libelle ; seul le fait de renvoyer
    // une valeur declenche la demande de confirmation.
    e.preventDefault();
    e.returnValue = "";
    return "";
  });
})();
