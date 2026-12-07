// Navegação dos slides: menu lateral, setas do teclado, cronômetro e notas
// gráficos plotly: acompanhar a largura do contêiner
function ajustaPlotly(root) {
  if (!window.Plotly) return;
  root = root || document;
  const gs = [...root.querySelectorAll('.js-plotly-plot')];
  if (root.classList && root.classList.contains('js-plotly-plot')) gs.push(root);
  gs.forEach(g => { try { Plotly.Plots.resize(g); } catch (e) {} });
}
$(document).on('shiny:value', e => setTimeout(() => ajustaPlotly(document.getElementById(e.name)), 60));

$(document).on('shiny:connected', () => {
  Shiny.addCustomMessageHandler('inativo', (msg) => {
    const d = document.createElement('div'); d.className = 'fila';
    d.innerHTML = '<div class="fila-card"><h2>Sessão encerrada por inatividade</h2>' +
      '<p>Havia pessoas esperando na fila, então sua vaga foi liberada.</p>' +
      '<p><a class="btn btn-primary" href="' + location.pathname + location.hash + '">Voltar à apresentação</a></p></div>';
    document.body.appendChild(d);
  });
});

// gráficos em .fill-col: mesma altura da coluna vizinha (medida na hora)
function igualaAlturas(root) {
  (root || document).querySelectorAll('.cols-eq').forEach(row => {
    const fill = row.querySelector(':scope > .fill-col'); if (!fill || !fill.offsetParent) return;
    const outros = [...row.children].filter(c => c !== fill);
    const h = Math.max(...outros.map(c => c.offsetHeight), window.innerHeight * 0.45);
    if (Math.abs(fill.offsetHeight - h) > 4) fill.style.height = h + 'px';
  });
}
$(window).on('resize', () => igualaAlturas(document.querySelector('.slide.active')));
$(document).on('shiny:value', () => setTimeout(() => igualaAlturas(document.querySelector('.slide.active')), 80));

$(function () {
  const slides = Array.from(document.querySelectorAll('.slide'));
  const links = Array.from(document.querySelectorAll('.toc a[data-target]'));
  const deck = document.querySelector('.deck');
  let cur = 0;

  function show(i) {
    i = Math.max(0, Math.min(slides.length - 1, i));
    slides.forEach((s, k) => s.classList.toggle('active', k === i));
    cur = i;
    const id = slides[i].id, sec = slides[i].dataset.sec;
    links.forEach(a => a.classList.toggle('active', a.dataset.target === id &&
      !(a.parentElement.classList.contains('toc-sec') && a.parentElement.querySelector('.toc-sub'))));
    document.querySelectorAll('.toc-sec').forEach(s => s.classList.toggle('open', s.dataset.sec === sec));
    const act = document.querySelector('.toc a.active');
    if (act) act.scrollIntoView({ block: 'nearest' });
    history.replaceState(null, '', '#' + id);
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('slide', id);
    document.getElementById('counter').textContent = (i + 1) + ' / ' + slides.length;
    const body = slides[i].querySelector('.slide-body'); if (body) body.scrollTop = 0;
    igualaAlturas(slides[i]);
    $(slides[i]).trigger('shown');
    // o Shiny 1.14 às vezes não percebe que um gráfico ficou visível após trocas rápidas de slide;
    // reavaliar o slide (bindAll) atualiza a visibilidade e o gráfico é desenhado
    [60, 800, 2500].forEach(ms => setTimeout(() => {
      if (cur === i && window.Shiny && Shiny.bindAll && Shiny.shinyapp && Shiny.shinyapp.isConnected()) {
        try { Shiny.bindAll(slides[i]); } catch (e) {}
      }
    }, ms));
    setTimeout(() => { window.dispatchEvent(new Event('resize')); ajustaPlotly(slides[i]); }, 30);
    // vídeo do último slide: toca ao entrar, para ao sair
    const v = document.getElementById('video-fim');
    if (v) { if (id === 'fim') { if (v.src !== v.dataset.src) v.src = v.dataset.src; } else if (!v.src.endsWith('about:blank')) v.src = 'about:blank'; }
  }
  links.forEach(a => a.addEventListener('click', e => {
    e.preventDefault();
    show(slides.findIndex(s => s.id === a.dataset.target));
    deck.classList.remove('show-toc-mobile');
  }));

  document.addEventListener('keydown', e => {
    if (/INPUT|TEXTAREA|SELECT/.test(e.target.tagName || '') || (e.target.closest && e.target.closest('.irs'))) return;
    const k = e.key;
    if (k === 'ArrowRight' || k === 'PageDown') { e.preventDefault(); show(cur + 1); }
    else if (k === 'ArrowLeft' || k === 'PageUp') { e.preventDefault(); show(cur - 1); }
    else if (k === 'Home') show(0);
    else if (k === 'End') show(slides.length - 1);
    else if (k === '+' || k === '=') setScale(scale + 0.1);
    else if (k === '-' || k === '_') setScale(scale - 0.1);
    else if (k === '0') setScale(1);
    else if (k.toLowerCase() === 'n') document.body.classList.toggle('show-notes');
    else if (k.toLowerCase() === 't') { deck.classList.toggle('hide-toc'); deck.classList.toggle('show-toc-mobile');
                                       setTimeout(() => window.dispatchEvent(new Event('resize')), 300); }
    else if (k.toLowerCase() === 'f') { if (!document.fullscreenElement) document.documentElement.requestFullscreen(); else document.exitFullscreen(); }
  });

  window.goTo = id => show(slides.findIndex(s => s.id === id));

  // barra de navegação (mouse e toque): menu, anterior, contador, próximo
  const nav = document.createElement('div'); nav.id = 'nav';
  nav.innerHTML = '<button id="nav-menu" aria-label="Menu de slides">☰</button>' +
                  '<button id="nav-prev" aria-label="Slide anterior">‹</button>' +
                  '<button id="nav-next" aria-label="Próximo slide">›</button>';
  document.body.appendChild(nav);
  nav.insertBefore(document.getElementById('counter'), document.getElementById('nav-next'));
  const mobile = () => window.matchMedia('(max-width: 900px)').matches;
  document.getElementById('nav-prev').addEventListener('click', () => show(cur - 1));
  document.getElementById('nav-next').addEventListener('click', () => show(cur + 1));
  document.getElementById('nav-menu').addEventListener('click', () => {
    if (mobile()) deck.classList.toggle('show-toc-mobile'); else deck.classList.toggle('hide-toc');
    setTimeout(() => window.dispatchEvent(new Event('resize')), 300);
  });
  // no celular, tocar fora do menu aberto fecha o menu
  document.querySelector('.stage').addEventListener('click', () => deck.classList.remove('show-toc-mobile'));

  // deslizar o dedo para os lados troca de slide (exceto sobre gráficos, controles e áreas roláveis)
  let x0 = null, y0 = null, alvo = null;
  document.addEventListener('touchstart', e => {
    if (e.touches.length !== 1) { x0 = null; return; }
    x0 = e.touches[0].clientX; y0 = e.touches[0].clientY; alvo = e.target;
  }, { passive: true });
  document.addEventListener('touchend', e => {
    if (x0 === null) return;
    const dx = e.changedTouches[0].clientX - x0, dy = e.changedTouches[0].clientY - y0; x0 = null;
    if (Math.abs(dx) < 60 || Math.abs(dx) < 1.5 * Math.abs(dy)) return;
    if (alvo && alvo.closest && alvo.closest('.js-plotly-plot, .irs, input, select, textarea, .qtable, .fig-zoom, .toc, iframe, details')) return;
    show(dx < 0 ? cur + 1 : cur - 1);
  }, { passive: true });
  // tamanho da fonte: + e − ajustam, 0 volta ao padrão (fica salvo neste navegador)
  let scale = 1; try { scale = parseFloat(localStorage.getItem('pvalor-escala')) || 1; } catch (e) {}
  const toast = document.createElement('div'); toast.id = 'toast'; document.body.appendChild(toast); let tt;
  function setScale(k, silent) {
    scale = Math.round(Math.min(1.8, Math.max(0.7, k)) * 10) / 10;
    document.documentElement.style.setProperty('--scale', scale);
    try { localStorage.setItem('pvalor-escala', scale); } catch (e) {}
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('escala', scale);
    setTimeout(() => window.dispatchEvent(new Event('resize')), 50);
    if (!silent) { toast.textContent = 'Fonte ' + Math.round(scale * 100) + '%'; toast.classList.add('on');
                   clearTimeout(tt); tt = setTimeout(() => toast.classList.remove('on'), 1200); }
  }
  setScale(scale, true);
  $(document).on('shiny:connected', () => Shiny.setInputValue('escala', scale));

  const start = slides.findIndex(s => '#' + s.id === location.hash);
  show(start >= 0 ? start : 0);

  // cronômetro: clique inicia/pausa, duplo clique zera
  let t0 = null, acc = 0; const el = document.getElementById('timer');
  const fmt = s => String(Math.floor(s / 60)).padStart(2, '0') + ':' + String(Math.floor(s % 60)).padStart(2, '0');
  const tick = () => { const s = acc + (t0 ? (Date.now() - t0) / 1000 : 0);
    el.textContent = (t0 ? '⏱ ' : '⏸ ') + fmt(s) + ' / 50:00';
    el.className = s > 50 * 60 ? 'over' : s > 42 * 60 ? 'warn' : ''; };
  el.addEventListener('click', () => { if (t0) { acc += (Date.now() - t0) / 1000; t0 = null; } else t0 = Date.now(); tick(); });
  el.addEventListener('dblclick', () => { t0 = null; acc = 0; tick(); });
  setInterval(tick, 500); tick();

  // botão "revelar" do quiz
  $(document).on('click', '#revelar', function () { document.querySelector('.quiz').classList.add('revealed');
    document.querySelectorAll('.quiz li').forEach(li => li.classList.add(li.dataset.ok === '1' ? 'right' : 'wrong'));
    document.getElementById('revelado').style.display = 'block'; });
});
