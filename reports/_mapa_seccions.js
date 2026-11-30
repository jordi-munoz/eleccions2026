// Mapes interactius per secció censal (informes de resultats de comunitat) -------
//
// Les dades les escriu _mapes_seccions.qmd a window.MAPA_SECCIONS:
//   geo          FeatureCollection de seccions (propietats: m = municipi,
//                s = districte-secció). Els vectors de valors segueixen el
//                mateix ordre que les seccions.
//   valors       {any: {familia: [% o null]}}; la clau "part" és la
//                participació. Una família que no es presentava aquell any no
//                hi és. null = secció sense dades o redibuixada
//   comparable   {any: [0/1]}: secció utilitzable per calcular canvis
//   eleccions    [{id, nom}]; comparacions [{id, nom, de, a}]
//   fams         [{id, nom, color}]
//   lim_res      {familia: [mínim, màxim]} de l'escala de resultats
//   lim_dif      {comparació: {familia: límit}} de l'escala de canvis (±)
//
// Cada mapa (R leaflet) crida mapaSeccions(map, "resultats" | "canvis") des
// d'onRender: hi afegeix la capa de seccions, els selectors i la llegenda.

(function () {
  var GRIS = "#d4d4d4";
  var CLAR = "#f3f3f3";
  var DIV = { neg: "#ec4647", mid: "#efefef", pos: "#1b64be" };

  function rgb(hex) {
    var n = parseInt(hex.slice(1), 16);
    return [(n >> 16) & 255, (n >> 8) & 255, n & 255];
  }
  function mescla(a, b, t) {
    var ca = rgb(a), cb = rgb(b);
    var c = ca.map(function (v, i) { return Math.round(v + (cb[i] - v) * t); });
    return "rgb(" + c.join(",") + ")";
  }
  function clamp(x) { return Math.max(0, Math.min(1, x)); }
  function fmt(x, d) { return x.toFixed(d).replace(".", ","); }
  function fmtPp(x) { return (x > 0 ? "+" : x < 0 ? "−" : "") + fmt(Math.abs(x), 1) + " pp"; }

  function select(etiqueta, opcions) {
    var lab = L.DomUtil.create("label", "mapa-sel");
    lab.appendChild(document.createTextNode(etiqueta));
    var s = L.DomUtil.create("select", "", lab);
    opcions.forEach(function (o) {
      var op = document.createElement("option");
      op.value = o.id;
      op.textContent = o.nom;
      s.appendChild(op);
    });
    return { lab: lab, sel: s };
  }

  window.mapaSeccions = function (map, mode) {
    var D = window.MAPA_SECCIONS;
    var n = D.geo.features.length;
    var fams = D.fams.concat([{ id: "part", nom: "Participació", color: "#257de0" }]);
    var famNom = {};
    fams.forEach(function (f) { famNom[f.id] = f; });

    // Fons gris clar i, per sobre dels polígons, noms de llocs (Esri, sense clau)
    var esri = "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/";
    L.tileLayer(esri + "World_Light_Gray_Base/MapServer/tile/{z}/{y}/{x}", {
      maxZoom: 16, attribution: "Fons: Esri"
    }).addTo(map);
    map.createPane("etiquetes");
    map.getPane("etiquetes").style.zIndex = 650;
    map.getPane("etiquetes").style.pointerEvents = "none";
    L.tileLayer(esri + "World_Light_Gray_Reference/MapServer/tile/{z}/{y}/{x}", {
      pane: "etiquetes", maxZoom: 16
    }).addTo(map);

    var estat = mode === "resultats" ?
      { a: D.eleccions[D.eleccions.length - 1].id, fam: fams[0].id } :
      { a: D.comparacions[0].id, fam: fams[0].id };

    // Valor d'una família: si no es presentava, 0 on la secció té dades
    function valor(any, fam, i) {
      var v = D.valors[any];
      if (v[fam]) return v[fam][i];
      return v.part[i] === null ? null : 0;
    }
    function presenta(any, fam) { return fam === "part" || !!D.valors[any][fam]; }
    function comp() {
      return D.comparacions.filter(function (c) { return c.id === estat.a; })[0];
    }
    function dif(i) {
      var c = comp();
      if (!D.comparable[c.de][i] || !D.comparable[c.a][i]) return null;
      var v0 = valor(c.de, estat.fam, i), v1 = valor(c.a, estat.fam, i);
      return v0 === null || v1 === null ? null : v1 - v0;
    }
    function color(i) {
      var f = famNom[estat.fam];
      if (mode === "resultats") {
        var v = D.valors[estat.a][estat.fam][i];
        if (v === null || v === undefined) return GRIS;
        var lim = D.lim_res[estat.fam];
        return mescla(CLAR, f.color, clamp((v - lim[0]) / (lim[1] - lim[0])));
      }
      var d = dif(i);
      if (d === null) return GRIS;
      var t = clamp(Math.abs(d) / D.lim_dif[estat.a][estat.fam]);
      return mescla(DIV.mid, d >= 0 ? DIV.pos : DIV.neg, t);
    }
    function tooltip(capa) {
      var i = capa.feature.properties.i, p = capa.feature.properties;
      var f = famNom[estat.fam];
      var cap = "<b>" + p.m + "</b><br><span class='mapa-sec'>Secció " + p.s + "</span><br>";
      if (mode === "resultats") {
        var v = D.valors[estat.a][estat.fam][i];
        return cap + (v === null ? "Sense dades (secció nova o redibuixada)" :
          f.nom + ": <b>" + fmt(v, 1) + " %</b>");
      }
      var c = comp(), d = dif(i);
      if (d === null) return cap + "Sense comparació (secció redibuixada o amb menys de 100 electors)";
      return cap + f.nom + ": " + fmt(valor(c.de, estat.fam, i), 1) + " % → " +
        fmt(valor(c.a, estat.fam, i), 1) + " % (<b>" + fmtPp(d) + "</b>)";
    }

    var capa = L.geoJSON(D.geo, {
      style: function () { return { weight: 0.3, color: "#ffffff", fillOpacity: 0.85 }; },
      onEachFeature: function (ft, l) {
        l.bindTooltip(tooltip, { sticky: true });
        l.on("mouseover", function () { l.setStyle({ weight: 2, color: "#333333" }); });
        l.on("mouseout", function () { l.setStyle({ weight: 0.3, color: "#ffffff" }); });
      }
    }).addTo(map);

    // Selectors
    var ctl = L.control({ position: "topright" });
    var selA, selF;
    ctl.onAdd = function () {
      var div = L.DomUtil.create("div", "mapa-ctl");
      L.DomEvent.disableClickPropagation(div);
      L.DomEvent.disableScrollPropagation(div);
      selA = mode === "resultats" ? select("Elecció", D.eleccions) : select("Comparació", D.comparacions);
      selF = select("Partit", fams);
      div.appendChild(selA.lab);
      div.appendChild(selF.lab);
      selA.sel.value = estat.a;
      selF.sel.value = estat.fam;
      selA.sel.addEventListener("change", function () { estat.a = selA.sel.value; actualitza(); });
      selF.sel.addEventListener("change", function () { estat.fam = selF.sel.value; actualitza(); });
      return div;
    };
    ctl.addTo(map);

    var lleg = L.control({ position: "bottomright" });
    var divLleg;
    lleg.onAdd = function () {
      divLleg = L.DomUtil.create("div", "mapa-lleg");
      return divLleg;
    };
    lleg.addTo(map);

    // Opcions de partit possibles per a l'elecció o la comparació triada
    function disponible(fam) {
      if (mode === "resultats") return presenta(estat.a, fam);
      var c = comp();
      return presenta(c.de, fam) || presenta(c.a, fam);
    }

    function llegenda() {
      var f = famNom[estat.fam], h;
      if (mode === "resultats") {
        var lim = D.lim_res[estat.fam];
        h = "<div class='mapa-lleg-t'>" + f.nom + " (%)</div>" +
          "<div class='mapa-grad' style='background:linear-gradient(to right," + CLAR + "," + f.color + ")'></div>" +
          "<div class='mapa-esc'><span>" + (lim[0] > 0 ? "≤ " : "") + fmt(lim[0], 0) + "</span><span>≥ " + fmt(lim[1], 0) + "</span></div>";
      } else {
        var l = D.lim_dif[estat.a][estat.fam];
        h = "<div class='mapa-lleg-t'>Canvi " + f.nom + " (pp)</div>" +
          "<div class='mapa-grad' style='background:linear-gradient(to right," + DIV.neg + "," + DIV.mid + "," + DIV.pos + ")'></div>" +
          "<div class='mapa-esc'><span>≤ −" + fmt(l, 0) + "</span><span>0</span><span>≥ +" + fmt(l, 0) + "</span></div>";
        var c = comp();
        if (!presenta(c.de, estat.fam) || !presenta(c.a, estat.fam)) {
          h += "<div class='mapa-nota'>No es presentava a alguna de les eleccions comparades: el canvi és tot el seu resultat.</div>";
        }
      }
      return h + "<div class='mapa-nota'><span class='mapa-gris'></span>Sense dades</div>";
    }

    function actualitza() {
      Array.prototype.forEach.call(selF.sel.options, function (o) { o.disabled = !disponible(o.value); });
      if (!disponible(estat.fam)) {
        estat.fam = fams[0].id;
        selF.sel.value = estat.fam;
      }
      capa.eachLayer(function (l) { l.setStyle({ fillColor: color(l.feature.properties.i) }); });
      divLleg.innerHTML = llegenda();
    }
    actualitza();
  };
})();
