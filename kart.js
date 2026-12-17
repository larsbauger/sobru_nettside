// Bytter farge og tekst på kommunene når noen endrer et valg i menyen.
// Alle tall, farger og tekster er laget i R (ny_dashboard.qmd). Her regnes ingenting ut.
function(el, x, data) {
  const kart = this;
  const felt = (id) => document.getElementById(id);
  let avspilling = null;

  function oppdater() {
    // SSB har tall for innvandrere bare for 15-29 år samlet, ikke etter kjønn
    const innvandrere = felt("gruppe").value === "Innvandrere";
    if (innvandrere) {
      felt("kjonn").value = "Begge kjønn";
      felt("alder").value = "15-29 år";
    }
    felt("kjonn").disabled = innvandrere;
    felt("alder").disabled = innvandrere;
    felt("aar_tekst").textContent = felt("aar").value;

    // Finn tallene for dette valget, og oppdater hver kommune
    const valg = [felt("gruppe").value, felt("kjonn").value,
                  felt("alder").value, felt("aar").value].join("|");
    const utvalg = data[valg];
    utvalg.kommunenr.forEach(function(nr, i) {
      const kommune = kart.layerManager.getLayer("shape", nr);
      kommune.setStyle({ fillColor: utvalg.farge[i] });
      kommune.setTooltipContent(utvalg.tekst[i]);
    });
  }

  function stopp() {
    clearInterval(avspilling);
    avspilling = null;
    felt("spill").textContent = "Spill av";
  }

  function spill() {
    if (avspilling) return stopp();
    const aar = felt("aar");
    if (aar.value === aar.max) aar.value = aar.min;
    oppdater();
    felt("spill").textContent = "Stopp";
    avspilling = setInterval(function() {
      aar.value = Number(aar.value) + 1;
      oppdater();
      if (aar.value === aar.max) stopp();
    }, 1000);
  }

  ["gruppe", "kjonn", "alder"].forEach((id) => felt(id).addEventListener("change", oppdater));
  felt("aar").addEventListener("input", function() { stopp(); oppdater(); });
  felt("spill").addEventListener("click", spill);
  oppdater();
}
