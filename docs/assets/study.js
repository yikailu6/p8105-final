(() => {
  "use strict";

  const study = window.studyData;
  const integer = new Intl.NumberFormat("en-US");
  const oneDecimal = new Intl.NumberFormat("en-US", {
    minimumFractionDigits: 1,
    maximumFractionDigits: 1
  });
  const percent = value => `${value.toFixed(2)}%`;

  if (study) {
    const yes = study.groups.find(group => group.smoked_trimester1);
    const no = study.groups.find(group => !group.smoked_trimester1);
    const stats = {
      eligible: integer.format(study.sample.eligible),
      original: integer.format(study.sample.original),
      excluded: integer.format(study.sample.excluded),
      "yes-n": integer.format(yes.total_births),
      "no-n": integer.format(no.total_births),
      "yes-pct": percent(yes.low_weight_pct),
      "no-pct": percent(no.low_weight_pct),
      "yes-weight": `${oneDecimal.format(yes.mean_weight_g)} g`,
      "no-weight": `${oneDecimal.format(no.mean_weight_g)} g`,
      "weight-difference": oneDecimal.format(no.mean_weight_g - yes.mean_weight_g),
      "point-difference": (yes.low_weight_pct - no.low_weight_pct).toFixed(2),
      "test-n": integer.format(study.models[0].test_births)
    };

    document.querySelectorAll("[data-stat]").forEach(node => {
      node.textContent = stats[node.dataset.stat];
    });
    document.querySelectorAll("[data-bar]").forEach(node => {
      const group = node.dataset.bar === "yes" ? yes : no;
      node.style.setProperty("--bar-size", `${100 * group.low_weight_pct / 20}%`);
    });

    const ageSelect = document.querySelector("#age-group");
    const ageChart = document.querySelector("[data-age-chart]");
    if (ageSelect && ageChart) {
      const ageGroups = [...new Set(study.age.map(row => row.age))];
      const maxUpper = Math.max(...study.age.map(row => row.upper_95));
      const tickInterval = 10;
      const tickCount = Math.ceil(maxUpper / tickInterval);
      const axisMax = tickInterval * tickCount;
      const position = value => `${100 * value / axisMax}%`;

      ageGroups.forEach(age => ageSelect.add(new Option(age, age)));
      ageSelect.value = ageGroups.includes("30–34") ? "30–34" : ageGroups[0];
      document.querySelector("[data-age-control]").hidden = false;

      const updateAgeChart = () => {
        const rows = document.createElement("ul");
        rows.className = "interval-rows";
        rows.setAttribute("aria-label", `Estimated low birth weight for maternal age ${ageSelect.value}`);
        study.age.filter(row => row.age === ageSelect.value).forEach(row => {
          const item = document.createElement("li");
          item.className = "interval-row";
          const dose = document.createElement("span");
          dose.className = "interval-dose";
          dose.textContent = row.dose;
          dose.setAttribute("aria-label", `${row.dose} cigarettes per day`);

          const mark = document.createElement("div");
          mark.className = "interval-mark";
          mark.setAttribute("aria-hidden", "true");
          mark.style.setProperty("--step", `${100 / tickCount}%`);
          mark.style.setProperty("--left", position(row.lower_95));
          mark.style.setProperty("--width", position(row.upper_95 - row.lower_95));
          mark.style.setProperty("--point", position(row.adjusted_pct));
          const interval = document.createElement("span");
          interval.className = "interval-range";
          const point = document.createElement("span");
          point.className = "interval-point";
          mark.append(interval, point);

          const value = document.createElement("span");
          value.className = "interval-number";
          value.textContent = percent(row.adjusted_pct);
          const ci = document.createElement("small");
          ci.textContent = `${row.lower_95.toFixed(2)}–${row.upper_95.toFixed(2)}%`;
          ci.setAttribute("aria-label", `95% confidence interval ${row.lower_95.toFixed(2)} to ${row.upper_95.toFixed(2)} percent`);
          value.append(ci);
          item.append(dose, mark, value);
          rows.append(item);
        });
        const axis = document.createElement("div");
        axis.className = "interval-axis";
        axis.setAttribute("aria-hidden", "true");
        const ticks = document.createElement("div");
        for (let step = 0; step <= tickCount; step += 1) {
          const tick = document.createElement("span");
          tick.textContent = `${tickInterval * step}%`;
          tick.style.left = position(tickInterval * step);
          ticks.append(tick);
        }
        axis.append(ticks);
        ageChart.replaceChildren(rows, axis);
      };

      ageSelect.addEventListener("change", updateAgeChart);
      updateAgeChart();
    }

    const modelResults = document.querySelector("[data-model-results]");
    if (modelResults) {
      study.models.forEach(model => {
        const row = modelResults.insertRow();
        const input = document.createElement("th");
        input.scope = "row";
        input.textContent = model.model.replace(/^Model \d+: /, "").replace(/^Age/, "Maternal age");
        row.append(input);
        row.insertCell().textContent = model.rmse.toFixed(7);
      });
    }
  }

  const video = document.querySelector("[data-video-url]");
  if (!video?.dataset.videoUrl) return;

  // Only embed a configured video from its published player URL.
  let url;
  try {
    url = new URL(video.dataset.videoUrl);
  } catch {
    return;
  }
  const isYouTube = ["www.youtube-nocookie.com", "www.youtube.com"].includes(url.hostname)
    && /^\/embed\/[\w-]{11}$/.test(url.pathname);
  const isVimeo = url.hostname === "player.vimeo.com" && /^\/video\/\d+$/.test(url.pathname);
  if (url.protocol !== "https:" || (!isYouTube && !isVimeo)) return;

  video.querySelector("iframe").src = url.href;
  video.querySelector("[data-video-outbound]").href = isYouTube
    ? `https://www.youtube.com/watch?v=${url.pathname.split("/").at(-1)}`
    : url.href;
  video.hidden = false;
  document.querySelector("[data-screencast-link]").hidden = false;
})();
