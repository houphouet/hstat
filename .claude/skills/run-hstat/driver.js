// Pilote Playwright de HStat : charge un jeu, ouvre les onglets, clique, lance
// des analyses réelles, relève les erreurs et prend des captures.
// Usage (depuis la racine du dépôt, serveur lancé par serve.sh) :
//   node .claude/skills/run-hstat/driver.js tour     [--tabs a,b] [--click] [--dark]
//   node .claude/skills/run-hstat/driver.js analyses [--tabs tests,ml]
//   node .claude/skills/run-hstat/driver.js eval     "<expression JS évaluée dans la page>"
// Options communes : --url http://127.0.0.1:4848/  --data <csv>|none  --out <dossier>  --full (page entière)  --dark
// Code de sortie 1 si une sortie est en erreur, une session perdue ou une exception de page.
const { chromium } = require('playwright');
const fs = require('fs');
const path = require('path');

const args = process.argv.slice(2);
const cmd = args[0] || 'tour';
const opt = (k, d) => { const i = args.indexOf('--' + k); return i < 0 ? d : (args[i + 1] && !args[i + 1].startsWith('--') ? args[i + 1] : true); };
const URL = opt('url', 'http://127.0.0.1:4848/');
const DATA = opt('data', path.join(__dirname, 'essai.csv'));
const OUT = opt('out', '/tmp/hstat-shots');
const TOUS = 'accueil,load,explore,clean,filter,descriptive,visualization,corrélation,tests,multiple,multivariate,genetique,qualitative,yield,threshold,diversity,epidemio,dl50,timeseries,ml,dl,design,dosage,cite';
// Boutons jamais cliqués par la tournée : ils effacent, installent ou ferment.
const DENY = /reset|vider|clear|supprim|delete|remov|réinit|reinit|annul|cancel|quit|logout|install/i;
fs.mkdirSync(OUT, { recursive: true });

const sleep = ms => new Promise(r => setTimeout(r, ms));
// Shiny pose la classe shiny-busy sur <html> pendant un calcul : on attend qu'elle reste absente.
async function idle(page, max = 120000) {
  const t0 = Date.now(); let calm = 0;
  while (Date.now() - t0 < max) {
    const busy = await page.evaluate(() => document.documentElement.classList.contains('shiny-busy')).catch(() => true);
    calm = busy ? 0 : calm + 1;
    if (calm >= 6) return true;
    await sleep(250);
  }
  return false;
}
const connecte = page => page.evaluate(() => !!(window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected())).catch(() => false);
// Les entrées du menu sont repliées par section : on passe par jQuery, comme l'application.
async function menu(page, tab) {
  const ok = await page.evaluate(t => { const a = document.querySelector('.sidebar-menu a[data-value="' + t + '"]');
    if (!a) return false; jQuery(a).trigger('click'); return true; }, tab);
  if (!ok) throw new Error('onglet inconnu : ' + tab);
  await sleep(400); await idle(page);
}
async function etat(page, tab) {
  return page.evaluate(tab => {
    const root = document.getElementById('shiny-tab-' + tab) || document;
    const vis = e => e.offsetParent || getComputedStyle(e).display !== 'none';
    const err = [...root.querySelectorAll('.shiny-output-error')]
      .filter(e => !e.classList.contains('shiny-output-error-validation') && vis(e))
      .map(e => (e.id || (e.parentElement || {}).id || '?') + ' : ' + (e.innerText || '').trim().slice(0, 160));
    const validation = [...root.querySelectorAll('.shiny-output-error-validation')].filter(e => e.offsetParent)
      .map(e => e.innerText.trim().slice(0, 120));
    const notif = [...document.querySelectorAll('.shiny-notification')]
      .map(n => n.className.replace(/.*shiny-notification-?/, '').trim() + ' : ' + n.innerText.trim().replace(/\s+/g, ' ').slice(0, 200));
    const lignes = [...root.querySelectorAll('table.dataTable tbody tr')].filter(r => r.offsetParent && !r.querySelector('.dataTables_empty')).length;
    const figures = [...root.querySelectorAll('.shiny-plot-output img, .plotly .main-svg')].filter(i => i.offsetParent).length;
    return { err, validation, notif, lignes, figures };
  }, tab);
}
// Les avertissements (lignes incomplètes écartées…) sont attendus sur essai.csv : seules les erreurs comptent.
const enErreur = e => e.err.length > 0 || e.notif.some(n => /^error/.test(n));
const viderNotifs = page => page.evaluate(() => document.querySelectorAll('.shiny-notification').forEach(n => n.remove()));
// Poser une valeur : selectize, bootstrap-select (pickerInput), <select> natif ou entrée quelconque.
async function poser(page, id, v) {
  await page.evaluate(([id, v]) => {
    const el = document.getElementById(id);
    if (el && el.selectize) { el.selectize.setValue(v); return; }
    if (el && jQuery(el).data('selectpicker')) { jQuery(el).selectpicker('val', v); jQuery(el).trigger('change'); return; }
    if (el && el.tagName === 'SELECT') { [...el.options].forEach(o => o.selected = [].concat(v).includes(o.value)); jQuery(el).trigger('change'); return; }
    Shiny.setInputValue(id, v);
  }, [id, v]);
  await sleep(400); await idle(page);
}
async function clic(page, id) { await page.evaluate(id => jQuery('#' + id).trigger('click'), id); await sleep(500); await idle(page); await sleep(800); }

async function ouvrir(page) {
  await page.goto(URL, { waitUntil: 'domcontentloaded' });
  // La première session compile l'application : jusqu'à une minute après un redémarrage.
  await page.waitForSelector('.sidebar-menu a[data-value="load"]', { timeout: 180000, state: 'attached' });
  await idle(page, 180000);
  if (opt('dark', false)) { await page.evaluate(() => window.hstatSetTheme('dark')); await sleep(500); }
  if (DATA === 'none') return;
  await menu(page, 'load');
  await page.setInputFiles('#file', DATA);
  await page.waitForFunction(() => /complete|termin/i.test((document.querySelector('#file_progress') || {}).innerText || ''), null, { timeout: 60000 }).catch(() => {});
  await idle(page);
  await clic(page, 'loadData');
  await page.waitForFunction(() => document.querySelectorAll('#shiny-tab-load table.dataTable tbody tr').length > 1, null, { timeout: 120000 })
    .catch(() => console.log('avertissement : aperçu du jeu non vu après le chargement'));
}

const capturer = (p, k) => p.locator(`#mv_${k}_metrics`).screenshot({ path: path.join(OUT, `analyse-${k}.png`) }).catch(() => {});
// Analyses réelles sur essai.csv : identifiants des modules, préfixe compris.
const ANALYSES = {
  tests: async p => {
    await poser(p, 'tests-responseVar', ['Rendement', 'Hauteur']); await poser(p, 'tests-factorVar', ['Traitement']);
    const r = {};
    for (const b of ['testNormalityRaw', 'testANOVA', 'testKruskal', 'testANOVAWelch', 'testART']) { await clic(p, 'tests-' + b); r[b] = await etat(p, 'tests'); }
    return r;
  },
  visualization: async p => {
    // Radar : X = les groupes, au moins trois Y numériques (une par axe), standardisées.
    await poser(p, 'visualization-vizType', 'radar'); await sleep(1000);
    await poser(p, 'visualization-vizXVar', 'Traitement');
    await poser(p, 'visualization-vizYVar', ['Rendement', 'Hauteur', 'Masse', 'Dose']);
    await poser(p, 'visualization-radarStandard', 'groupes');
    await sleep(1500); await idle(p);
    const r = { radar: await etat(p, 'visualization') };
    r.bilan = await p.evaluate(() => (document.getElementById('visualization-radarBilan') || {}).innerText || '');
    return r;
  },
  multiple: async p => {
    await poser(p, 'tests-multiResponse', ['Rendement']); await poser(p, 'tests-multiFactor', ['Traitement', 'Bloc']);
    await clic(p, 'tests-runMultiple'); return { runMultiple: await etat(p, 'multiple') };
  },
  multivariate: async p => {
    // Le catalogue ne montre la configuration qu'une fois la méthode choisie.
    await p.evaluate(() => window.mvSelectMethod('Analyse en Composantes Principales (ACP)', 'quanti'));
    await sleep(1500); await idle(p);
    await poser(p, 'pcaVars', ['Rendement', 'Hauteur', 'Masse', 'Dose']);
    await clic(p, 'pcaRun'); const r = { acp: await etat(p, 'multivariate') };
    // Régressions : le modèle le plus stable est proposé d'office.
    for (const [k, titre, cat, y] of [['regmult', 'Régression linéaire multiple', 'quanti', 'Rendement'],
                                      ['logit', 'Régression logistique / multinomiale', 'quali', 'Statut']]) {
      await p.evaluate(([t, c]) => window.mvSelectMethod(t, c), [titre, cat]);
      await sleep(1500); await idle(p);
      await poser(p, `mv_${k}_y`, y); await poser(p, `mv_${k}_x`, ['Hauteur', 'Masse', 'Dose', 'Traitement', 'Bloc']);
      await clic(p, `mv_${k}_run`); r[k] = await etat(p, 'multivariate');
      r[k].choix = await p.evaluate(k => /Modèle retenu : [^\n]*/.exec((document.getElementById(`mv_${k}_metrics`) || {}).innerText || '')?.[0] || '', k);
      await capturer(p, k);
    }
    return r;
  },
  dl50: async p => {
    await poser(p, 'dl50-source', 'donnees'); await sleep(1000);
    await poser(p, 'dl50-colDose', 'Dose'); await poser(p, 'dl50-colN', 'Effectif'); await poser(p, 'dl50-colMorts', 'Morts');
    await clic(p, 'dl50-importerDonnees'); return { import: await etat(p, 'dl50') };
  },
  ml: async p => {
    await poser(p, 'ml-mlTarget', 'Rendement'); await poser(p, 'ml-mlPreds', ['Hauteur', 'Masse', 'Traitement', 'Bloc']);
    await clic(p, 'ml-mlRun'); return { entrainement: await etat(p, 'ml') };
  },
  threshold: async p => {
    await poser(p, 'threshold-effFactor', 'Traitement'); await poser(p, 'threshold-effControl', 'T0'); await poser(p, 'threshold-effResponse', ['Rendement']);
    await clic(p, 'threshold-effCompute'); return { efficacite: await etat(p, 'threshold') };
  },
  diversity: async p => {
    await poser(p, 'diversity-divSite', 'Bloc'); await poser(p, 'diversity-divEspece', 'Traitement'); await poser(p, 'diversity-divAbondance', 'Effectif');
    await clic(p, 'diversity-divCalculer'); return { indices: await etat(p, 'diversity') };
  },
  genetique: async p => {
    await poser(p, 'genetique-genGen', 'Traitement'); await poser(p, 'genetique-genRep', 'Bloc'); await poser(p, 'genetique-genTraits', ['Rendement', 'Hauteur']);
    await clic(p, 'genetique-genCalculer'); return { calcul: await etat(p, 'genetique') };
  },
};

(async () => {
  const browser = await chromium.launch();
  const page = await browser.newPage({ viewport: { width: 1440, height: 950 } });
  // Les statistiques de diffusion (GoatCounter) ne doivent pas partir d'un essai automatique.
  await page.route(/gc\.zgo\.at|goatcounter\.com/, r => r.fulfill({ status: 204, body: '' }));
  const pageErr = [];
  page.on('pageerror', e => pageErr.push(String(e).slice(0, 200)));
  page.on('console', m => { if (m.type() === 'error') pageErr.push('console : ' + m.text().slice(0, 200)); });
  page.on('crash', () => pageErr.push('CRASH'));
  let echec = false;
  await ouvrir(page);

  if (cmd === 'eval') {
    console.log(JSON.stringify(await page.evaluate(args[1]), null, 1));
  } else if (cmd === 'analyses') {
    for (const tab of String(opt('tabs', Object.keys(ANALYSES).join(','))).split(',')) {
      await menu(page, tab); await sleep(1000);
      let r; try { r = await ANALYSES[tab](page); } catch (e) { r = { exception: e.message.slice(0, 200) }; }
      await page.screenshot({ path: `${OUT}/analyse-${tab}.png`, fullPage: !!opt('full', false) });
      const ko = r.exception || Object.values(r).some(v => v && v.err && enErreur(v));
      echec = echec || !!ko;
      console.log((ko ? 'ÉCHEC ' : 'ok    ') + tab, JSON.stringify(r).slice(0, 600));
      await viderNotifs(page);
    }
  } else {
    const rapport = [];
    for (const tab of String(opt('tabs', TOUS)).split(',')) {
      const r = { tab, boutons: [], cliques: 0 };
      await viderNotifs(page);  // une notification de l'onglet précédent n'est pas un défaut de celui-ci
      try { await menu(page, tab); } catch (e) { r.ouverture = { exception: e.message }; echec = true; rapport.push(r); continue; }
      await sleep(800);
      r.ouverture = await etat(page, tab);
      await page.screenshot({ path: `${OUT}/${tab}.png`, fullPage: !!opt('full', false) });
      if (opt('click', false)) {
        const ids = await page.evaluate(tab => [...document.getElementById('shiny-tab-' + tab).querySelectorAll('button.action-button, a.action-button')]
          .filter(b => b.id && b.offsetParent && !b.disabled && !b.closest('details:not([open])')).map(b => [b.id, (b.innerText || '').trim().slice(0, 50)]), tab);
        // Un bouton d'un bloc replié (« details » fermé) n'est pas cliquable sans l'ouvrir : il est sauté.
        // noWaitAfter : certains clics laissent Playwright attendre une navigation qui ne vient pas.
        for (const [id, txt] of ids) {
          if (DENY.test(id) || DENY.test(txt)) continue;
          await viderNotifs(page);
          try { await page.locator('#' + id.replace(/([^\w-])/g, '\\$1')).first().click({ timeout: 4000, noWaitAfter: true }); }
          catch (e) { r.boutons.push({ id, etat: 'non cliquable' }); continue; }
          r.cliques++;
          await idle(page); await sleep(600);
          // Une fenêtre modale laissée ouverte rend tous les clics suivants « non cliquables ».
          await page.evaluate(() => { const m = jQuery('.modal.in, .modal.show'); if (m.length) { m.find('[data-dismiss=modal]').first().trigger('click'); m.modal('hide'); } });
          await sleep(300);
          const e = await etat(page, tab), ok = await connecte(page);
          if (!ok || enErreur(e)) { r.boutons.push({ id, txt, session: ok, ...e }); echec = true; }
          if (!ok) await ouvrir(page), await menu(page, tab);
        }
      }
      if (enErreur(r.ouverture)) echec = true;
      rapport.push(r);
      console.log((enErreur(r.ouverture) || r.boutons.length ? 'ÉCHEC ' : 'ok    ') + tab,
        `erreurs=${r.ouverture.err.length} tableaux=${r.ouverture.lignes} figures=${r.ouverture.figures}` +
        (opt('click', false) ? ` boutons_cliqués=${r.cliques} en_défaut=${r.boutons.length}` : ''));
    }
    fs.writeFileSync(`${OUT}/rapport.json`, JSON.stringify({ rapport, pageErr }, null, 1));
  }
  if (pageErr.length) { echec = true; console.log('Erreurs de page :', JSON.stringify(pageErr)); }
  console.log(`captures et rapport : ${OUT}`);
  await browser.close();
  process.exit(echec ? 1 : 0);
})().catch(e => { console.error(e); process.exit(2); });
