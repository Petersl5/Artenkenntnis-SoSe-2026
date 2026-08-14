# =========================
# Herbar-Webseite: Karte links, Suchliste rechts (responsiv)
# =========================
library(sf)
library(mapview)
library(leaflet)
library(leafpop)
library(htmlwidgets)
library(jsonlite)

# -------------------------
# 1. Daten laden
# -------------------------
gpkg_path <- "herbarliste.gpkg"
daten <- st_read(gpkg_path, quiet = TRUE)

# -------------------------
# 2. MULTIPOINT → POINT + Koordinaten
# -------------------------
daten <- st_cast(daten, "POINT")
daten <- st_transform(daten, 4326)
coords <- st_coordinates(daten)
daten$lon <- coords[, "X"]
daten$lat <- coords[, "Y"]

# -------------------------
# 3. Subset für Popup – Spalten auswählen & umbenennen
# -------------------------
popup_spalten <- c(
  "Sammelnr.", "Artname", "Artname..DE.", "Familie", "Autor",
  "Fundort", "Koordinaten", "Höhe", "Datum", "Leg.", "Det.",
  "Rote.Liste", "Merkmale", "Standortbeschr."
)
popup_spalten <- intersect(popup_spalten, names(daten))
daten_popup <- daten[, popup_spalten]

names(daten_popup) <- dplyr::recode(names(daten_popup),
                                    "Sammelnr."       = "Sammelnummer",
                                    "Artname"         = "Artname (wiss.)",
                                    "Artname..DE."    = "Artname (dt.)",
                                    "Familie"         = "Familie",
                                    "Autor"           = "Autor",
                                    "Fundort"         = "Fundort",
                                    "Koordinaten"     = "Koordinaten (UTM)",
                                    "Höhe"            = "Höhe",
                                    "Datum"           = "Datum",
                                    "Leg."            = "Leg.",
                                    "Det."            = "Det.",
                                    "Rote.Liste"      = "Rote Liste Status (2018)",
                                    "Merkmale"        = "Merkmale",
                                    "Standortbeschr." = "Standortbeschreibung"
)

# -------------------------
# 4. Karte erstellen
# -------------------------
karte <- mapview(
  daten_popup,
  popup       = popupTable(daten_popup,
                           zcol       = names(st_drop_geometry(daten_popup)),
                           feature.id = FALSE),
  layer.name  = " ",
  col.regions = "#2c5f2e",
  color       = "#2c5f2e",
  cex         = 5,
  alpha       = 0.8,
  label       = daten_popup$Sammelnummer
)

m <- karte@map %>%
  leaflet::removeLayersControl() %>%
  addLabelOnlyMarkers(
    lng   = daten$lon,
    lat   = daten$lat,
    label = as.character(daten$Sammelnr.),
    labelOptions = labelOptions(
      noHide    = TRUE,
      direction = "top",
      textOnly  = TRUE,
      textsize  = "11px",
      style     = list(
        "font-family"      = "Arial, sans-serif",
        "font-weight"      = "bold",
        "color"            = "#ffffff",
        "background-color" = "#2c5f2e",
        "padding"          = "2px 5px",
        "border-radius"    = "3px"
      )
    ),
    options = markerOptions(interactive = FALSE)
  )

# -------------------------
# 5. Karte temporär speichern + postMessage-Listener
# -------------------------
tmp <- tempfile(fileext = ".html")
htmlwidgets::saveWidget(m, file = tmp, selfcontained = TRUE)

karten_listener <- '
<script>
window.addEventListener("message", function(e) {
  if (!e.data || e.data.typ !== "zoomZuPunkt") return;
  var map = HTMLWidgets.getInstance(document.querySelector(".leaflet")).getMap();

  // Erst zoomen
  map.setView([e.data.lat, e.data.lon], e.data.zoom || 15);

  // Nach dem Zoom alle Marker sammeln und den passenden finden
  setTimeout(function() {
    var gefunden = null;
    var minDist  = 9999;

    map.eachLayer(function(layer) {
      // FeatureGroup / LayerGroup rekursiv
      if (typeof layer.eachLayer === "function") {
        layer.eachLayer(function(sub) {
          if (typeof sub.eachLayer === "function") {
            sub.eachLayer(function(subsub) {
              if (subsub.getLatLng && subsub.getPopup && subsub.getPopup()) {
                var ll   = subsub.getLatLng();
                var dist = Math.abs(ll.lat - e.data.lat) + Math.abs(ll.lng - e.data.lon);
                if (dist < minDist) { minDist = dist; gefunden = subsub; }
              }
            });
          } else if (sub.getLatLng && sub.getPopup && sub.getPopup()) {
            var ll   = sub.getLatLng();
            var dist = Math.abs(ll.lat - e.data.lat) + Math.abs(ll.lng - e.data.lon);
            if (dist < minDist) { minDist = dist; gefunden = sub; }
          }
        });
      } else if (layer.getLatLng && layer.getPopup && layer.getPopup()) {
        var ll   = layer.getLatLng();
        var dist = Math.abs(ll.lat - e.data.lat) + Math.abs(ll.lng - e.data.lon);
        if (dist < minDist) { minDist = dist; gefunden = layer; }
      }
    });

    if (gefunden) {
      gefunden.openPopup();
    }
  }, 100);
});
</script>
'
karte_zeilen <- readLines(tmp, encoding = "UTF-8")
body_end <- which(grepl("</body>", karte_zeilen))[1]
karte_zeilen <- append(karte_zeilen, karten_listener, after = body_end - 1)
writeLines(karte_zeilen, "karte.html", useBytes = TRUE)

# -------------------------
# 6. Punktdaten als JSON
# -------------------------
punkte_json <- toJSON(data.frame(
  sammelnr = as.character(daten$Sammelnr.),
  artname  = as.character(daten$Artname),
  lon      = daten$lon,
  lat      = daten$lat
), auto_unbox = TRUE)

# -------------------------
# 7. Finale index.html
# -------------------------
html_final <- sprintf('<!DOCTYPE html>
<html lang="de">
<head>
  <meta charset="UTF-8">
  <meta name="viewport" content="width=device-width, initial-scale=1.0">
  <title>Herbarbelege</title>
  <style>
    * { box-sizing: border-box; margin: 0; padding: 0; }

    body {
      font-family: Arial, sans-serif;
      display: flex;
      flex-direction: column;
      height: 100vh;
      overflow: hidden;
    }

    /* Header */
    #header {
      background: #f8f8f6;
      border-bottom: 2px solid #2c5f2e;
      padding: 12px 24px;
      font-family: Georgia, serif;
      box-shadow: 0 2px 6px rgba(0,0,0,0.15);
      flex-shrink: 0;
      z-index: 1000;
      display: flex;
      align-items: center;
      justify-content: space-between;
      gap: 12px;
    }
    #header-text h1 { font-size: 1.4em; color: #1a1a1a; }
    #header-text p  { font-size: 0.85em; color: #555; margin-top: 4px; }

    /* Hamburger-Button (nur mobil sichtbar) */
    #burger-btn {
      display: none;
      flex-direction: column;
      justify-content: center;
      gap: 5px;
      cursor: pointer;
      background: #2c5f2e;
      border: none;
      border-radius: 6px;
      padding: 8px 10px;
      flex-shrink: 0;
    }
    #burger-btn span {
      display: block;
      width: 22px;
      height: 2px;
      background: white;
      border-radius: 2px;
      transition: all 0.3s;
    }

    /* Hauptbereich */
    #main {
      display: flex;
      flex: 1;
      overflow: hidden;
      position: relative;
    }

    /* Karte links */
    #karte-container {
      flex: 1;
      position: relative;
    }
    #karte-container iframe {
      width: 100%%;
      height: 100%%;
      border: none;
    }

    /* Liste rechts – Desktop */
    #liste-container {
      width: 320px;
      flex-shrink: 0;
      display: flex;
      flex-direction: column;
      border-left: 2px solid #2c5f2e;
      background: #fff;
      overflow: hidden;
      transition: transform 0.3s ease;
    }

    #suche-wrapper {
      padding: 10px 12px;
      background: #f8f8f6;
      border-bottom: 1px solid #ddd;
    }
    #suche-wrapper label {
      font-size: 0.82em;
      color: #444;
      display: block;
      margin-bottom: 5px;
    }
    #suchfeld {
      width: 100%%;
      padding: 6px 10px;
      border: 1px solid #bbb;
      border-radius: 4px;
      font-size: 0.88em;
      outline: none;
    }
    #suchfeld:focus { border-color: #2c5f2e; }
    #treffer-anzahl {
      font-size: 0.78em;
      color: #888;
      margin-top: 5px;
      display: block;
    }

    #tabelle-wrapper {
      overflow-y: auto;
      flex: 1;
    }
    table {
      width: 100%%;
      border-collapse: collapse;
      font-size: 0.85em;
    }
    thead th {
      background: #2c5f2e;
      color: white;
      padding: 8px 10px;
      text-align: left;
      position: sticky;
      top: 0;
      z-index: 1;
    }
    thead th:first-child { width: 75px; }
    tbody tr {
      cursor: pointer;
      transition: background 0.15s;
    }
    tbody tr:nth-child(even) { background: #f5f5f3; }
    tbody tr:hover           { background: #d4e8d4; }
    tbody tr.aktiv           { background: #2c5f2e; color: white; }
    tbody td { padding: 6px 10px; border-bottom: 1px solid #eee; }
    tbody td:first-child { width: 75px; }

    /* Fußzeile */
    #footer {
      background: #f8f8f6;
      border-top: 1px solid #ccc;
      padding: 5px 24px;
      font-size: 0.72em;
      color: #666;
      flex-shrink: 0;
    }

    /* ---- Mobil ---- */
    @media (max-width: 700px) {

      #burger-btn { display: flex; }

      #header-text p { display: none; }
      #header-text h1 { font-size: 1.1em; }

      /* Liste als Overlay von rechts */
      #liste-container {
        position: absolute;
        top: 0; right: 0; bottom: 0;
        width: 85vw;
        max-width: 340px;
        z-index: 500;
        border-left: 2px solid #2c5f2e;
        box-shadow: -4px 0 16px rgba(0,0,0,0.18);
        transform: translateX(100%%);  /* versteckt */
      }

      #liste-container.offen {
        transform: translateX(0);     /* sichtbar */
      }

      /* Abdunklung hinter der Liste */
      #overlay {
        display: none;
        position: absolute;
        inset: 0;
        background: rgba(0,0,0,0.35);
        z-index: 499;
      }
      #overlay.aktiv { display: block; }

      #footer { display: none; }
    }
  </style>
</head>
<body>

<div id="header">
  <div id="header-text">
    <h1>Herbarbelege</h1>
    <h5>SoSe 2026 | Anna Bader, Theo Kind, Alexandra Müller, Lina Peters</h5>
    <p>Interaktive Übersichtskarte der Fundorte.
       Klick auf einen Punkt öffnet Details &middot;
       Suche rechts zoomt zur Fundstelle &middot</p>
  </div>
  <button id="burger-btn" aria-label="Artenliste öffnen" onclick="toggleListe()">
    <span></span><span></span><span></span>
  </button>
</div>

<div id="main">

  <div id="overlay" onclick="toggleListe()"></div>

  <div id="karte-container">
    <iframe id="karte-iframe" src="karte.html"></iframe>
  </div>

  <div id="liste-container">
    <div id="suche-wrapper">
      <label for="suchfeld">Sammelnummer oder Artname suchen:</label>
      <input type="text" id="suchfeld" placeholder="z. B. 131 oder Ranunculus bulbos…">
      <span id="treffer-anzahl"></span>
    </div>
    <div id="tabelle-wrapper">
      <table>
        <thead>
          <tr>
            <th>Nr.</th>
            <th>Artname</th>
          </tr>
        </thead>
        <tbody id="tabelle-body"></tbody>
      </table>
    </div>
  </div>

</div>

<div id="footer">
  <strong>Rote-Liste-Status nach:</strong>
  Metzing, D.; Garve, E.; Matzke-Hajek, G. et al. (2018): Rote Liste und Gesamtartenliste der
  Farn- und Blütenpflanzen (Trachaeophyta) Deutschlands. –
  In: Metzing, D.; Hofbauer, N.; Ludwig, G. &amp; Matzke-Hajek, G. (Red.):
  Rote Liste gefährdeter Tiere, Pflanzen und Pilze Deutschlands. Band 7: Pflanzen. –
  Münster (Landwirtschaftsverlag). – Naturschutz und Biologische Vielfalt 70 (7): 13–358. 
</div>

<script>
const punkte = %s;

const tbody    = document.getElementById("tabelle-body");
const suchfeld = document.getElementById("suchfeld");
const anzahl   = document.getElementById("treffer-anzahl");
let aktiveZeile = null;

// Hamburger-Logik
function toggleListe() {
  const liste   = document.getElementById("liste-container");
  const overlay = document.getElementById("overlay");
  liste.classList.toggle("offen");
  overlay.classList.toggle("aktiv");
}

// Klick in Liste → Karte zoomen + Liste auf Mobil schließen
function zoomZuPunkt(p) {
  document.getElementById("karte-iframe").contentWindow.postMessage({
    typ: "zoomZuPunkt",
    lat: p.lat,
    lon: p.lon,
    zoom: 17    
  }, "*");
  // auf Mobil Liste automatisch schließen
  if (window.innerWidth <= 700) {
    const liste   = document.getElementById("liste-container");
    const overlay = document.getElementById("overlay");
    liste.classList.remove("offen");
    overlay.classList.remove("aktiv");
  }
}

function zeigeTabelle(gefiltert) {
  tbody.innerHTML = "";
  anzahl.textContent = gefiltert.length + " Einträge";
  gefiltert.forEach(function(p) {
    const tr = document.createElement("tr");
    tr.innerHTML =
      "<td>" + p.sammelnr + "</td>" +
      "<td><em>" + (p.artname || "–") + "</em></td>";
    tr.addEventListener("click", function() {
      if (aktiveZeile) aktiveZeile.classList.remove("aktiv");
      tr.classList.add("aktiv");
      aktiveZeile = tr;
      zoomZuPunkt(p);
    });
    tbody.appendChild(tr);
  });
}

suchfeld.addEventListener("input", function() {
  const q = this.value.toLowerCase();
  const gefiltert = punkte.filter(function(p) {
    return p.sammelnr.toLowerCase().includes(q) ||
           (p.artname && p.artname.toLowerCase().includes(q));
  });
  zeigeTabelle(gefiltert);
});

zeigeTabelle(punkte);
</script>

</body>
</html>', punkte_json)

writeLines(html_final, "index.html", useBytes = TRUE)

cat("Fertig! index.html + karte.html in dasselbe GitHub-Repository laden.\n")