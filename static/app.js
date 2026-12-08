let estado = null;
let modelo = null;
let posicoes = {};
let layoutBounds = { width: 1200, height: 600 };
let elementosCards = {};
let edgeEls = [];
let colIdx = {};
let selecionadoId = null;
let hoverId = null;
let mostrarConexoes = true;
let escopoAtual = "tcc";
let filtroEditor = "todas";
let filtroSemestreEditor = "todos";
let toastTimer = null;
let debounceHoras = null;
let tooltipTimer = null;

let zoomLevel = 1;
let panX = 24;
let panY = 16;

const CARD_W = 154;
const CARD_H = 58;
const COL_GAP = 80;
const ROW_GAP = 18;
const BOARD_PAD_X = 36;
const BOARD_TOP_H = 68;
const BOARD_PAD_Y = 36;
const MAX_LINHAS_CONCLUIDAS = 10;

const $ = id => document.getElementById(id);
const esc = s => String(s).replace(/[&<>"']/g, c => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c]));
const ehConcluida = n => n.noCategoria === "cumprida" || n.noCategoria === "suposicao";

// ───────── Câmera (Zoom & Pan) ─────────
function aplicarCamera() {
  const stage = $("canvas-stage");
  const board = $("board-area");
  stage.style.transform = `translate3d(${panX}px, ${panY}px, 0) scale(${zoomLevel})`;
  $("zoom-indicator").textContent = `${Math.round(zoomLevel * 100)}%`;

  const step = 24 * zoomLevel;
  board.style.backgroundSize = `${step}px ${step}px`;
  board.style.backgroundPosition = `${panX}px ${panY}px`;
}

function ajustarZoom(delta) {
  const board = $("board-area");
  zoomNoPonto(board.clientWidth / 2, board.clientHeight / 2, zoomLevel + delta);
}

function zoomNoPonto(screenX, screenY, novoZoom) {
  const clamped = Math.min(2.2, Math.max(0.35, Number(novoZoom.toFixed(3))));
  if (clamped === zoomLevel) return;
  const worldX = (screenX - panX) / zoomLevel;
  const worldY = (screenY - panY) / zoomLevel;
  zoomLevel = clamped;
  panX = screenX - worldX * zoomLevel;
  panY = screenY - worldY * zoomLevel;
  aplicarCamera();
}

function resetarZoom100() {
  zoomLevel = 1;
  panX = 24;
  panY = 16;
  aplicarCamera();
}

function enquadrarGrafo() {
  const board = $("board-area");
  const keys = Object.keys(posicoes);
  if (keys.length === 0) return;

  let minX = Infinity, minY = Infinity, maxX = -Infinity, maxY = -Infinity;
  keys.forEach(k => {
    const p = posicoes[k];
    minX = Math.min(minX, p.x);
    minY = Math.min(minY, p.y - 38);
    maxX = Math.max(maxX, p.x + CARD_W);
    maxY = Math.max(maxY, p.y + CARD_H);
  });

  const contentW = Math.max(200, maxX - minX);
  const contentH = Math.max(200, maxY - minY);
  const pad = 42;
  const availW = Math.max(300, board.clientWidth - pad * 2);
  const availH = Math.max(300, board.clientHeight - pad * 2);

  const fitScale = Math.min(1.05, Math.max(0.38, Math.min(availW / contentW, availH / contentH)));
  zoomLevel = Number(fitScale.toFixed(3));
  panX = (board.clientWidth - contentW * zoomLevel) / 2 - minX * zoomLevel;
  panY = (board.clientHeight - contentH * zoomLevel) / 2 - minY * zoomLevel;
  aplicarCamera();
}

function centralizarGrafo() {
  const board = $("board-area");
  const keys = Object.keys(posicoes);
  if (keys.length === 0) return;

  let minX = Infinity, minY = Infinity, maxX = -Infinity, maxY = -Infinity;
  keys.forEach(k => {
    const p = posicoes[k];
    minX = Math.min(minX, p.x);
    minY = Math.min(minY, p.y - 38);
    maxX = Math.max(maxX, p.x + CARD_W);
    maxY = Math.max(maxY, p.y + CARD_H);
  });

  const cx = (minX + maxX) / 2;
  const cy = (minY + maxY) / 2;
  panX = board.clientWidth / 2 - cx * zoomLevel;
  panY = board.clientHeight / 2 - cy * zoomLevel;
  aplicarCamera();
}

(function inicializarInteracoesQuadro() {
  const board = $("board-area");
  let panning = false;
  let startX = 0;
  let startY = 0;

  board.addEventListener("wheel", e => {
    if (e.target.closest(".editor-modal")) return;
    e.preventDefault();
    esconderTooltip();
    const rect = board.getBoundingClientRect();
    const fator = e.deltaY < 0 ? 1.1 : 0.91;
    zoomNoPonto(e.clientX - rect.left, e.clientY - rect.top, zoomLevel * fator);
  }, { passive: false });

  board.addEventListener("pointerdown", e => {
    if (
      e.target.closest(".node-card") ||
      e.target.closest("#inspector") ||
      e.target.closest(".board-toolbar") ||
      e.target.closest(".editor-backdrop")
    ) return;
    esconderTooltip();
    panning = true;
    startX = e.clientX - panX;
    startY = e.clientY - panY;
    board.classList.add("panning");
  });

  window.addEventListener("pointermove", e => {
    if (!panning) return;
    panX = e.clientX - startX;
    panY = e.clientY - startY;
    aplicarCamera();
  });

  window.addEventListener("pointerup", () => {
    if (!panning) return;
    panning = false;
    board.classList.remove("panning");
  });
})();

// ───────── Tooltips Explicativos ao Passar o Mouse ─────────
function posicionarTooltip(x, y) {
  const tt = $("hover-tooltip");
  if (!tt.classList.contains("visible")) return;
  const pad = 12;
  const rect = tt.getBoundingClientRect();
  let left = x + 14;
  let top = y + 14;
  if (left + rect.width > window.innerWidth - pad) left = Math.max(pad, x - rect.width - 12);
  if (top + rect.height > window.innerHeight - pad) top = Math.max(pad, y - rect.height - 12);
  tt.style.left = left + "px";
  tt.style.top = top + "px";
}

function mostrarTooltipHtml(html, x, y, atraso = 75) {
  clearTimeout(tooltipTimer);
  tooltipTimer = setTimeout(() => {
    const tt = $("hover-tooltip");
    tt.innerHTML = html;
    tt.classList.add("visible");
    posicionarTooltip(x, y);
  }, atraso);
}

function esconderTooltip() {
  clearTimeout(tooltipTimer);
  const tt = $("hover-tooltip");
  if (tt) tt.classList.remove("visible");
}

function textoExplicativoCard(no) {
  const m = modelo;
  const feita = ehConcluida(no);
  const crit = m && m.critico.has(no.noId);
  const base = estado.respSemestreRef;

  let situacao = "";
  if (no.noEstadoAtual === "Reprovada") {
    situacao = "Reprovada: tem prioridade máxima para ser refeita assim que os pré-requisitos permitirem.";
  } else if (no.noCategoria === "cumprida") {
    situacao = "Concluída e confirmada por você.";
  } else if (no.noCategoria === "suposicao") {
    situacao = "Contada como concluída por suposição (período anterior ao semestre base).";
  } else if (no.noCategoria === "cursando") {
    situacao = "Em andamento neste semestre; liberará suas dependentes no próximo.";
  } else if (no.noSemestrePlanejado === base) {
    situacao = `Recomendada para cursar agora no ${base}º semestre.`;
  } else if (no.noSemestrePlanejado != null) {
    situacao = `Planejada para o ${no.noSemestrePlanejado}º semestre.`;
  } else {
    situacao = no.noDetalhe || "Aguardando liberação de pré-requisitos.";
  }

  let extra = "";
  if (no.noSemestreMinimo && !feita) {
    extra += `<div class="tt-info-box">&#128197; <strong>Regra do PPC:</strong> exige estar no mínimo no <strong>${no.noSemestreMinimo}º semestre</strong> para iniciar.</div>`;
  }

  if (!feita && crit) {
    const proxCriticas = (m.deps[no.noId] || [])
      .filter(cid => m.critico.has(cid))
      .map(cid => m.mapa[cid] ? m.mapa[cid].noNome : cid);
    const totalDesc = m.desc[no.noId] ? m.desc[no.noId].size : 0;

    let impacto = "Qualquer atraso ou reprovação nela empurra diretamente a entrega do TCC.";
    if (proxCriticas.length > 0 && totalDesc > 0) {
      impacto = `Trava diretamente <strong>${esc(proxCriticas.join(", "))}</strong> e impacta ${totalDesc} matéria(s) até o TCC — se atrasar, o TCC atrasa.`;
    } else if (proxCriticas.length > 0) {
      impacto = `Trava diretamente <strong>${esc(proxCriticas.join(", "))}</strong> — se atrasar, o TCC atrasa.`;
    }

    extra += `
      <div class="tt-gargalo-box">
        <div class="tt-gargalo-head">&#9888; Gargalo (Caminho Crítico)</div>
        <div class="tt-gargalo-desc">Está na maior sequência de pré-requisitos até o TCC (0 semestres de folga). ${impacto}</div>
      </div>`;
  } else if (!feita && no.noNoCaminhoTCC && m && m.downTCC[no.noId] != null && estado.respConclusaoTCC) {
    const total = estado.respConclusaoTCC - base + 1;
    const semPlan = no.noSemestrePlanejado ?? base;
    const folga = (total - m.downTCC[no.noId] + 1) - (semPlan - base + 1);
    const qtdDesb = m.desc[no.noId] ? m.desc[no.noId].size : 0;
    const txtFolga = folga > 0 ? `Folga de até ${folga} semestre(s) em relação ao TCC.` : "Sem folga no plano atual.";
    extra += `<div class="tt-info-box">${txtFolga}${qtdDesb > 0 ? ` Desbloqueia ${qtdDesb} disciplina(s).` : ""}</div>`;
  } else if (!feita && !no.noNoCaminhoTCC) {
    extra += `<div class="tt-info-box">Disciplina complementar: não bloqueia o TCC diretamente.</div>`;
  }

  return `
    <div class="tt-title">${esc(no.noNome)}</div>
    <div class="tt-meta">${esc(no.noId)} • ${no.noSemestre}º sem. do PPC • ${no.noCargaHoraria}h</div>
    <div class="tt-body">${esc(situacao)}</div>
    ${extra}
    <div class="tt-hint">Clique para ver dependências ou alterar status</div>`;
}

document.addEventListener("pointerover", e => {
  const alvoTip = e.target.closest("[data-tip]");
  if (alvoTip && !e.target.closest(".node-card")) {
    mostrarTooltipHtml(`<div class="tt-body">${esc(alvoTip.dataset.tip)}</div>`, e.clientX, e.clientY, 180);
  }
});

document.addEventListener("pointermove", e => {
  posicionarTooltip(e.clientX, e.clientY);
});

document.addEventListener("pointerout", e => {
  const alvoTip = e.target.closest("[data-tip]");
  if (alvoTip && !alvoTip.contains(e.relatedTarget)) {
    esconderTooltip();
  }
});

function alternarSidebar() {
  $("sidebar").classList.toggle("collapsed");
}

function alternarLegenda() {
  $("legend-popover").classList.toggle("open");
}

document.addEventListener("click", e => {
  const pop = $("legend-popover");
  if (pop.classList.contains("open") && !e.target.closest(".header-right")) {
    pop.classList.remove("open");
  }
});

function mostrarToast(texto) {
  const el = $("toast");
  el.textContent = texto;
  el.classList.add("show");
  if (toastTimer) clearTimeout(toastTimer);
  toastTimer = setTimeout(() => el.classList.remove("show"), 3400);
}

// ───────── Comunicação ─────────
async function chamar(url, corpo, reenquadrar) {
  try {
    const res = await fetch(url, corpo === undefined ? undefined : {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify(corpo)
    });
    if (!res.ok) throw new Error("HTTP " + res.status);
    estado = await res.json();
    escopoAtual = estado.respEscopo || escopoAtual;
    renderizar(reenquadrar);
    return true;
  } catch (e) {
    mostrarToast("Erro de comunicação com o servidor (" + e.message + ")");
    return false;
  }
}

async function recalcular(preservarEdicoes = false, reenquadrar = true) {
  const sem = parseInt($("semestre-ref").value, 10) || 1;
  const horas = Math.min(600, Math.max(30, parseInt($("horas").value, 10) || 400));
  if (!preservarEdicoes) {
    selecionadoId = null;
    $("inspector").style.display = "none";
  }
  await chamar("/api/configurar", {
    reqPPCId: $("ppc-select").value || null,
    reqSemestreRef: sem,
    reqLimiteHoras: horas,
    reqModoOferta: "adiantamento",
    reqEscopo: escopoAtual,
    reqPreservarEdicoes: preservarEdicoes
  }, reenquadrar);
}

async function alterarEscopo(novoEscopo) {
  if (escopoAtual === novoEscopo) return;
  escopoAtual = novoEscopo;
  atualizarBotoesEscopo();
  await recalcular(true, true);
}

async function marcar(id, novoEstado) {
  esconderTooltip();
  const ok = await chamar("/api/editar", { reqCodigo: id, reqEstado: novoEstado }, false);
  if (!ok) return;
  const d = estado.respDiffAnterior;
  if (d && d.diffSuposicoesQuebradas.length > 0) {
    const q = d.diffSuposicoesQuebradas;
    mostrarToast(q.length + " disciplina(s) voltaram a pendente por dependerem dessa: " + q.slice(0, 3).join(", ") + (q.length > 3 ? "..." : ""));
  } else if (d && /alterada|antecipada/.test(d.diffResumo)) {
    mostrarToast(d.diffResumo);
  }
}

async function marcarLote(ids, novoEstado) {
  if (!ids || ids.length === 0) return;
  const ok = await chamar("/api/editar-lote", { reqCodigosLote: ids, reqEstadoLote: novoEstado }, false);
  if (ok) mostrarToast(`${ids.length} disciplina(s) atualizada(s).`);
}

function concluirAnterioresAoBase() {
  if (!estado || !estado.respNos) return;
  const base = estado.respSemestreRef;
  const ids = estado.respNos
    .filter(n => n.noSemestre < base && !ehConcluida(n))
    .map(n => n.noId);
  marcarLote(ids, "ConcluidaConfirmada");
}

// ───────── Análise do grafo (TCC ou Curso completo) ─────────
function analisar(est) {
  const cadeiaTCC = est.respNos.filter(n => n.noNoCaminhoTCC);
  const visiveis = escopoAtual === "curso" ? est.respNos.slice() : cadeiaTCC;
  const mapa = {};
  visiveis.forEach(n => { mapa[n.noId] = n; });

  const restantes = visiveis.filter(n => !ehConcluida(n));
  const rest = new Set(restantes.map(n => n.noId));

  const prereqs = {}, deps = {};
  restantes.forEach(n => {
    prereqs[n.noId] = n.noPreRequisitos.filter(p => rest.has(p));
    deps[n.noId] = [];
  });
  restantes.forEach(n => prereqs[n.noId].forEach(p => deps[p].push(n.noId)));

  // Caminho crítico sempre calculado sobre as matérias restantes da cadeia do TCC
  const restTCC = cadeiaTCC.filter(n => !ehConcluida(n));
  const setRestTCC = new Set(restTCC.map(n => n.noId));
  const preTCC = {}, depTCC = {};
  restTCC.forEach(n => {
    preTCC[n.noId] = n.noPreRequisitos.filter(p => setRestTCC.has(p));
    depTCC[n.noId] = [];
  });
  restTCC.forEach(n => preTCC[n.noId].forEach(p => depTCC[p].push(n.noId)));

  const upTCC = {}, downTCC = {};
  const calcUpTCC = id => upTCC[id] ?? (upTCC[id] = 1 + Math.max(0, ...preTCC[id].map(calcUpTCC)));
  const calcDownTCC = id => downTCC[id] ?? (downTCC[id] = 1 + Math.max(0, ...depTCC[id].map(calcDownTCC)));
  restTCC.forEach(n => { calcUpTCC(n.noId); calcDownTCC(n.noId); });

  const cadeiaMax = restTCC.length ? Math.max(...restTCC.map(n => upTCC[n.noId] + downTCC[n.noId] - 1)) : 0;
  const critico = new Set(restTCC.filter(n => upTCC[n.noId] + downTCC[n.noId] - 1 === cadeiaMax).map(n => n.noId));

  const anc = {}, desc = {};
  const calcAnc = id => anc[id] ?? (anc[id] = new Set(prereqs[id].flatMap(p => [p, ...calcAnc(p)])));
  const calcDesc = id => desc[id] ?? (desc[id] = new Set(deps[id].flatMap(d => [d, ...calcDesc(d)])));
  restantes.forEach(n => { calcAnc(n.noId); calcDesc(n.noId); });

  // Redução transitiva para manter o grafo limpo
  const arestas = [];
  restantes.forEach(v => {
    prereqs[v.noId].forEach(u => {
      const redundante = prereqs[v.noId].some(w => w !== u && anc[w].has(u));
      if (!redundante) {
        const ehCrit = critico.has(u) && critico.has(v.noId) && upTCC[v.noId] === upTCC[u] + 1;
        arestas.push({ u, v: v.noId, crit: ehCrit });
      }
    });
  });

  const horasRestantes = restantes.reduce((s, n) => s + n.noCargaHoraria, 0);
  const horasRestantesTCC = restTCC.reduce((s, n) => s + n.noCargaHoraria, 0);
  return {
    cadeiaTCC, visiveis, mapa, restantes, restTCC, rest,
    prereqs, deps, downTCC, cadeiaMax, critico, anc, desc, arestas,
    horasRestantes, horasRestantesTCC
  };
}

// ───────── Controles e painéis laterais ─────────
function atualizarBotoesEscopo() {
  const bTcc = $("btn-escopo-tcc");
  const bCurso = $("btn-escopo-curso");
  if (bTcc) bTcc.classList.toggle("active", escopoAtual === "tcc");
  if (bCurso) bCurso.classList.toggle("active", escopoAtual === "curso");
}

function preencherControles() {
  atualizarBotoesEscopo();
  const selPPC = $("ppc-select");
  if (selPPC.options.length === 0) {
    estado.respPPCsDisponiveis.forEach(p => {
      const o = document.createElement("option");
      o.value = p.ppcId;
      o.textContent = `${p.ppcCurso} — ${p.ppcVersao}`;
      selPPC.appendChild(o);
    });
  }
  selPPC.value = estado.respPPCAtivo.ppcId;
  $("ppc-header-sub").textContent = `${estado.respPPCAtivo.ppcInstituicao} • ${estado.respPPCAtivo.ppcCurso}`;

  const selSem = $("semestre-ref");
  if (selSem.options.length === 0) {
    const max = Math.max(8, ...estado.respNos.map(n => n.noSemestre));
    for (let s = 1; s <= max; s++) {
      const o = document.createElement("option");
      o.value = String(s);
      o.textContent = `${s}º Semestre`;
      selSem.appendChild(o);
    }
  }
  selSem.value = String(estado.respSemestreRef);
  if (document.activeElement !== $("horas")) $("horas").value = estado.respLimiteHoras;

  const qtdEditadas = contarEdicoesManuais();
  const badge = $("edit-count-badge");
  if (badge) badge.textContent = qtdEditadas > 0 ? `${qtdEditadas} ajuste(s)` : "";
}

function atualizarProgressoTCC() {
  const lista = escopoAtual === "curso" ? estado.respNos : modelo.cadeiaTCC;
  const rotulo = escopoAtual === "curso" ? "Curso" : "TCC";
  const feitas = lista.filter(ehConcluida);
  const total = lista.length || 1;
  const pct = Math.round((feitas.length / total) * 100);
  const hF = feitas.reduce((s, n) => s + n.noCargaHoraria, 0);
  const hT = lista.reduce((s, n) => s + n.noCargaHoraria, 0);
  $("tcc-progress-text").textContent = `${rotulo}: ${feitas.length}/${lista.length} (${pct}%) • ${hF}/${hT}h`;
  $("tcc-fill").style.width = pct + "%";

  const desb = estado.respDesbloqueioTCC;
  const fimTCC = estado.respConclusaoTCC;
  const fimCurso = estado.respConclusaoCurso;
  const fEl = $("forecast-text");
  if (fEl) {
    if (escopoAtual === "curso" && fimCurso) {
      fEl.textContent = `TCC: ${fimTCC ? fimTCC + "º" : "—"} sem. • Formatura: ${fimCurso}º sem.`;
    } else {
      fEl.textContent = `Proj. TCC: ${desb ? desb + "º" : "—"} sem. • TCC: ${fimTCC ? fimTCC + "º" : "—"} sem.`;
    }
  }
}

function contarEdicoesManuais() {
  const base = estado.respSemestreRef;
  return estado.respNos.filter(n =>
    ["ConcluidaConfirmada", "EmAndamento", "Dispensada", "Reprovada"].includes(n.noEstadoAtual) ||
    (n.noSemestre < base && n.noEstadoAtual === "Pendente")
  ).length;
}

function editou() {
  return contarEdicoesManuais() > 0;
}

function renderizarResumo() {
  const m = modelo;
  const el = $("sidebar-feedback");
  if (!el || !estado.respIniciado) return;

  const d = estado.respDiffAnterior;
  const diffHtml = d
    ? `<div class="alert-box alert-diff" style="margin-bottom:0;"><strong>Previsão atualizada:</strong> ${esc(d.diffResumo)}</div>`
    : "";

  const trajeto = estado.respTrajetoTCC || [];
  const limite = estado.respLimiteHoras;
  let errHtml = "";
  if (m.restantes.length > 0 && trajeto.length === 0) {
    const maior = m.visiveis.reduce((a, n) => n.noCargaHoraria > a.noCargaHoraria ? n : a, m.visiveis[0]);
    errHtml = `<div class="alert-box alert-err" style="margin-bottom:0;"><strong>Limite insuficiente (${limite}h):</strong> ${esc(maior.noNome)} exige ${maior.noCargaHoraria}h.</div>`;
  }

  const resetHtml = editou()
    ? `<button type="button" class="secondary btn-xs" style="width:100%;" onclick="recalcular(false, true)">Restaurar progressão ideal</button>`
    : "";

  el.innerHTML = `${errHtml}${diffHtml}${resetHtml}`;
}

function alternarConexoes() {
  mostrarConexoes = !mostrarConexoes;
  $("btn-conexoes").className = mostrarConexoes ? "active-tool" : "";
  atualizarDestaque();
}

// ───────── Layout: colunas = semestres planejados ─────────
function calcularLayout() {
  const m = modelo;
  const base = estado.respSemestreRef;
  const desbTCC = estado.respDesbloqueioTCC;
  const ultimoTCC = estado.respConclusaoTCC;
  const ultimoCurso = estado.respConclusaoCurso;
  const horasDoSem = Object.fromEntries((estado.respTrajetoTCC || []).map(s => [s.semNumero, s.semHoras]));
  const stepX = CARD_W + COL_GAP;
  const stepY = CARD_H + ROW_GAP;
  const lanes = [];

  const feitas = m.visiveis.filter(ehConcluida).sort((a, b) => a.noSemestre - b.noSemestre || a.noNome.localeCompare(b.noNome));
  const maxLinhasDone = escopoAtual === "curso" ? 12 : MAX_LINHAS_CONCLUIDAS;
  for (let i = 0; i < feitas.length; i += maxLinhasDone) {
    lanes.push({
      titulo: i === 0 ? "Concluídas" : "Concluídas (cont.)",
      sub: i === 0 ? `${feitas.length} disciplina(s)` : "",
      nos: feitas.slice(i, i + maxLinhasDone),
      tipo: "feitas"
    });
  }

  const porSem = {};
  const semPlano = [];
  m.restantes.forEach(n => {
    if (n.noSemestrePlanejado == null) semPlano.push(n);
    else (porSem[n.noSemestrePlanejado] = porSem[n.noSemestrePlanejado] || []).push(n);
  });
  const linha = {};
  Object.keys(porSem).map(Number).sort((a, b) => a - b).forEach(s => {
    const lista = porSem[s];
    const chave = n => {
      const ps = m.prereqs[n.noId].filter(p => linha[p] !== undefined);
      return ps.length ? ps.reduce((a, p) => a + linha[p], 0) / ps.length : 1e6;
    };
    lista.sort((a, b) =>
      (chave(a) - chave(b)) ||
      ((m.critico.has(b.noId) ? 1 : 0) - (m.critico.has(a.noId) ? 1 : 0)) ||
      ((b.noNoCaminhoTCC ? 1 : 0) - (a.noNoCaminhoTCC ? 1 : 0)) ||
      (a.noSemestre - b.noSemestre) || a.noNome.localeCompare(b.noNome));
    lista.forEach((n, i) => { linha[n.noId] = i; });
    const h = horasDoSem[s] ?? lista.reduce((t, n) => t + n.noCargaHoraria, 0);
    const marcos = [];
    if (s === base) marcos.push("agora");
    if (s === desbTCC && s !== ultimoTCC) marcos.push("Proj. TCC");
    if (s === ultimoTCC) marcos.push("TCC");
    if (escopoAtual === "curso" && s === ultimoCurso && s !== ultimoTCC) marcos.push("Fim");
    const sufixo = marcos.length ? ` • ${marcos.join(" • ")}` : "";
    lanes.push({
      titulo: `${s}º Semestre${sufixo}`,
      sub: `${h}h / ${estado.respLimiteHoras}h`,
      nos: lista,
      tipo: s === base ? "base" : "plano"
    });
  });
  if (semPlano.length) lanes.push({ titulo: "Sem previsão", sub: "não coube em 24 semestres", nos: semPlano, tipo: "plano" });

  posicoes = {};
  colIdx = {};
  let maxLinhas = 1;
  lanes.forEach((lane, i) => {
    maxLinhas = Math.max(maxLinhas, lane.nos.length);
    lane.nos.forEach((n, r) => {
      posicoes[n.noId] = { x: BOARD_PAD_X + i * stepX, y: BOARD_TOP_H + r * stepY, colIdx: i };
      colIdx[n.noId] = i;
    });
  });

  layoutBounds = {
    width: Math.max(600, BOARD_PAD_X * 2 + lanes.length * stepX - COL_GAP),
    height: Math.max(400, BOARD_TOP_H + maxLinhas * stepY - ROW_GAP + BOARD_PAD_Y)
  };

  $("lane-guides").style.width = layoutBounds.width + "px";
  $("lane-guides").style.height = layoutBounds.height + "px";
  $("lane-guides").innerHTML = lanes.map((lane, i) => {
    const left = BOARD_PAD_X + i * stepX - COL_GAP / 2;
    return `<div class="lane-col" style="left:${left}px; width:${stepX}px; height:${layoutBounds.height}px;">
      <div class="lane-header ${lane.tipo === "base" ? "base-sem" : ""}" style="width:${CARD_W}px;">${esc(lane.titulo)}<span class="lane-sub">${esc(lane.sub || " ")}</span></div>
    </div>`;
  }).join("");
}

function renderizar(reenquadrar) {
  if (!estado || !estado.respNos) return;
  preencherControles();
  modelo = analisar(estado);
  atualizarProgressoTCC();
  renderizarResumo();
  calcularLayout();
  renderizarCards();
  desenharArestas();
  if (reenquadrar) enquadrarGrafo();
  renderizarInspetor();
  if ($("editor-backdrop").classList.contains("open")) {
    renderizarListaEditor();
  }
}

function renderizarCards() {
  const layer = $("nodes-layer");
  layer.innerHTML = "";
  elementosCards = {};
  const base = estado.respSemestreRef;
  const etapas = new Set(estado.respEtapasTCCIds || []);

  modelo.visiveis.forEach(no => {
    const p = posicoes[no.noId];
    if (!p) return;
    const feita = ehConcluida(no);
    let cat, dot;
    if (no.noEstadoAtual === "Reprovada") { cat = "cat-reprovada"; dot = "dot-reprovada"; }
    else if (no.noCategoria === "cumprida") { cat = "cat-cumprida"; dot = "dot-cumprida"; }
    else if (no.noCategoria === "suposicao") { cat = "cat-suposicao"; dot = "dot-suposicao"; }
    else if (no.noCategoria === "cursando") { cat = "cat-cursando"; dot = "dot-cursando"; }
    else if (no.noSemestrePlanejado === base) { cat = "cat-sugerida"; dot = "dot-sugerida"; }
    else { cat = "cat-futuro"; dot = "dot-futuro"; }

    const crit = modelo.critico.has(no.noId);
    const alvo = etapas.has(no.noId);
    const foraTcc = escopoAtual === "curso" && !no.noNoCaminhoTCC;
    const card = document.createElement("div");
    card.className = ["node-card", cat, crit ? "critico" : "", alvo ? "tcc-alvo" : "", foraTcc ? "fora-tcc" : ""].filter(Boolean).join(" ");
    card.dataset.id = no.noId;
    card.style.width = CARD_W + "px";
    card.style.height = CARD_H + "px";
    card.style.left = p.x + "px";
    card.style.top = p.y + "px";

    let direita = "";
    if (feita) {
      direita = `<span class="node-pill ${no.noCategoria === "cumprida" ? "pill-done" : "pill-assumed"}">${no.noCategoria === "cumprida" ? "&#10003;" : "~"}</span>`;
    } else {
      const tags = [];
      if (no.noEstadoAtual === "Reprovada") tags.push('<span class="tag-reprovada">rep.</span>');
      if (crit) tags.push('<span class="tag-gargalo">gargalo</span>');
      if (alvo) tags.push('<span class="tag-tcc">TCC</span>');
      else if (foraTcc) tags.push('<span class="tag-curso">curso</span>');
      direita = tags.join("");
    }

    card.innerHTML = `
      <div class="node-top">
        <span class="node-meta-left"><i class="state-dot ${dot}"></i><span>${no.noCargaHoraria}h</span></span>
        <span style="display:flex; gap:4px; align-items:center;">${direita}</span>
      </div>
      <div class="node-title">${esc(no.noNome)}</div>`;

    elementosCards[no.noId] = card;
    habilitarArrastoESelecao(card, no);
    card.addEventListener("pointerenter", e => {
      hoverId = no.noId;
      atualizarDestaque();
      mostrarTooltipHtml(textoExplicativoCard(no), e.clientX, e.clientY, 75);
    });
    card.addEventListener("pointerleave", () => {
      hoverId = null;
      atualizarDestaque();
      esconderTooltip();
    });
    layer.appendChild(card);
  });
  atualizarDestaque();
}

// ───────── Ligações ─────────
function desenharArestas() {
  const svg = $("edges-layer");
  const NS = "http://www.w3.org/2000/svg";
  svg.setAttribute("width", layoutBounds.width);
  svg.setAttribute("height", layoutBounds.height);
  svg.innerHTML = "";
  edgeEls = [];
  if (!modelo) return;

  const defs = document.createElementNS(NS, "defs");
  [["muted", "#b6c2d0"], ["crit", "#f59e0b"], ["anc", "#2563eb"], ["desc", "#0d9488"]].forEach(([id, cor]) => {
    const mk = document.createElementNS(NS, "marker");
    mk.setAttribute("id", "seta-" + id);
    mk.setAttribute("markerWidth", "8"); mk.setAttribute("markerHeight", "8");
    mk.setAttribute("refX", "7"); mk.setAttribute("refY", "4");
    mk.setAttribute("orient", "auto"); mk.setAttribute("markerUnits", "userSpaceOnUse");
    const p = document.createElementNS(NS, "path");
    p.setAttribute("d", "M 1 1 L 7.5 4 L 1 7 Z");
    p.setAttribute("fill", cor);
    mk.appendChild(p);
    defs.appendChild(mk);
  });
  svg.appendChild(defs);

  modelo.arestas.forEach(a => {
    const pu = posicoes[a.u], pv = posicoes[a.v];
    if (!pu || !pv) return;
    const x1 = pu.x + CARD_W, y1 = pu.y + CARD_H / 2;
    const x2 = pv.x - 2, y2 = pv.y + CARD_H / 2;
    const dx = Math.max(24, Math.abs(x2 - x1) * 0.5);
    const path = document.createElementNS(NS, "path");
    path.setAttribute("d", `M ${x1} ${y1} C ${x1 + dx} ${y1}, ${x2 - dx} ${y2}, ${x2} ${y2}`);
    path.setAttribute("fill", "none");
    svg.appendChild(path);
    edgeEls.push({ ...a, span: (colIdx[a.v] ?? 0) - (colIdx[a.u] ?? 0), el: path });
  });
  atualizarDestaque();
}

function atualizarDestaque() {
  if (!modelo) return;
  const foco = hoverId || selecionadoId;
  const m = modelo;
  const ancs = foco && m.anc[foco] ? m.anc[foco] : new Set();
  const descs = foco && m.desc[foco] ? m.desc[foco] : new Set();
  const ativos = foco ? new Set([foco, ...ancs, ...descs]) : null;

  Object.entries(elementosCards).forEach(([id, el]) => {
    const alvoObj = m.mapa[id];
    const feita = alvoObj ? ehConcluida(alvoObj) : false;
    el.classList.toggle("dim", !!ativos && !ativos.has(id) && !feita);
    el.classList.toggle("selecionado", id === selecionadoId);
  });

  edgeEls.forEach(e => {
    let cor = "#b6c2d0", w = 1.3, op = 0.85, mk = "muted";
    if (foco) {
      const noAnc = (e.v === foco || ancs.has(e.v)) && ancs.has(e.u);
      const noDesc = (e.u === foco || descs.has(e.u)) && descs.has(e.v);
      if (noAnc) { cor = "#2563eb"; w = 2.2; op = 1; mk = "anc"; }
      else if (noDesc) { cor = "#0d9488"; w = 2.2; op = 1; mk = "desc"; }
      else op = 0.07;
    } else if (e.crit) {
      cor = "#f59e0b"; w = 2.3; op = 1; mk = "crit";
    } else if (!mostrarConexoes) {
      op = 0;
    } else if (e.span > 1) {
      w = 1; op = 0.38;
    }
    e.el.setAttribute("stroke", cor);
    e.el.setAttribute("stroke-width", w);
    e.el.setAttribute("opacity", op);
    e.el.setAttribute("marker-end", `url(#seta-${mk})`);
    if (foco && op === 1) e.el.parentNode.appendChild(e.el);
  });
}

// ───────── Cartões arrastáveis e seleção ─────────
function habilitarArrastoESelecao(card, no) {
  let arrastando = false, moveu = false;
  let origX = 0, origY = 0, startX = 0, startY = 0;

  card.addEventListener("pointerdown", e => {
    e.stopPropagation();
    esconderTooltip();
    arrastando = true; moveu = false;
    origX = posicoes[no.noId].x; origY = posicoes[no.noId].y;
    startX = e.clientX; startY = e.clientY;
    card.setPointerCapture(e.pointerId);
  });
  card.addEventListener("pointermove", e => {
    if (!arrastando) return;
    const dx = (e.clientX - startX) / zoomLevel;
    const dy = (e.clientY - startY) / zoomLevel;
    if (Math.abs(dx) > 3 || Math.abs(dy) > 3) moveu = true;
    if (!moveu) return;
    card.classList.add("dragging");
    posicoes[no.noId].x = Math.max(12, origX + dx);
    posicoes[no.noId].y = Math.max(42, origY + dy);
    card.style.left = posicoes[no.noId].x + "px";
    card.style.top = posicoes[no.noId].y + "px";
    desenharArestas();
  });
  card.addEventListener("pointerup", e => {
    arrastando = false;
    card.classList.remove("dragging");
    card.releasePointerCapture(e.pointerId);
    if (!moveu) selecionar(selecionadoId === no.noId ? null : no.noId);
  });
}

function selecionar(id) {
  selecionadoId = id;
  atualizarDestaque();
  renderizarInspetor();
}

function renderizarInspetor() {
  const box = $("inspector");
  const no = selecionadoId && modelo && modelo.mapa[selecionadoId];
  if (!no) { box.style.display = "none"; return; }
  const m = modelo;
  const feita = ehConcluida(no);
  const crit = m.critico.has(no.noId);

  let porque;
  if (feita) {
    porque = no.noCategoria === "suposicao"
      ? "Contada como concluída porque pertence a um semestre anterior ao semestre base. Se não concluiu, marque \"Ainda não\" ou \"Reprovei\"."
      : "Disciplina já cumprida.";
  } else {
    const sem = no.noSemestrePlanejado;
    const partes = [];
    if (no.noEstadoAtual === "Reprovada") partes.push("Marcada como reprovada: entra com prioridade máxima assim que os pré-requisitos permitirem.");
    else if (no.noCategoria === "cursando") partes.push("Você está cursando esta disciplina.");
    else if (sem != null) partes.push(`Planejada para o ${sem}º semestre.`);

    if (no.noSemestreMinimo) {
      partes.push(`Regra do PPC: exige estar no mínimo no ${no.noSemestreMinimo}º semestre.`);
    }

    if (crit) {
      partes.push("Está no caminho crítico (gargalo): se for adiada, o TCC também atrasa.");
    } else if (no.noNoCaminhoTCC && sem != null && estado.respConclusaoTCC && m.downTCC[no.noId] != null) {
      const total = estado.respConclusaoTCC - estado.respSemestreRef + 1;
      const folga = (total - m.downTCC[no.noId] + 1) - (sem - estado.respSemestreRef + 1);
      partes.push(folga > 0
        ? `Tem folga de até ${folga} semestre(s) em relação à cadeia do TCC, desde que a carga horária permita.`
        : "Sem folga no plano atual: adiar esta disciplina atrasa o TCC.");
    } else if (!no.noNoCaminhoTCC) {
      partes.push("Não bloqueia diretamente o TCC, mas é obrigatória para a integralização do curso.");
    }
    if (m.desc[no.noId] && m.desc[no.noId].size > 0) partes.push(`Libera ${m.desc[no.noId].size} disciplina(s).`);
    porque = partes.join(" ");
  }

  const rel = id => {
    const n = estado.respNos.find(x => x.noId === id);
    if (!n) return "";
    const f = ehConcluida(n);
    const visivelNoQuadro = !!modelo.mapa[n.noId];
    return `<button type="button" class="rel ${f ? "done" : ""}" data-id="${n.noId}" ${visivelNoQuadro ? "" : 'title="Visível ao alternar para Todas do curso"'}>${f ? "&#10003; " : ""}${esc(n.noNome)}</button>`;
  };
  const libera = estado.respNos
    .filter(n => (escopoAtual === "curso" || n.noNoCaminhoTCC) && n.noPreRequisitos.includes(no.noId))
    .map(n => n.noId);
  const est = no.noEstadoAtual;
  const ativoFeita = ["ConcluidaConfirmada", "ConcluidaPorSuposicao", "Dispensada"].includes(est);
  const ativoCurs = est === "EmAndamento";
  const ativoRep = est === "Reprovada";

  box.style.display = "block";
  box.innerHTML = `
    <div class="insp-top">
      <div>
        <div class="insp-title">${esc(no.noNome)}</div>
        <div class="insp-badges">
          <span class="insp-chip">${esc(no.noId)}</span>
          <span class="insp-chip">${no.noSemestre}º Semestre do PPC • ${no.noCargaHoraria}h</span>
          ${no.noSemestreMinimo ? `<span class="insp-chip">Mín. ${no.noSemestreMinimo}º sem.</span>` : ""}
          ${feita ? '<span class="insp-chip ok">Concluída</span>' : ""}
          ${crit ? '<span class="insp-chip crit" data-tip="Sem folga na cadeia mais longa até o TCC.">Gargalo</span>' : ""}
        </div>
      </div>
      <button type="button" class="secondary btn-xs" id="insp-fechar">Fechar</button>
    </div>
    <div class="insp-detail">${esc(porque)}</div>
    <div class="insp-deps">
      <div class="rel-row"><b>Pré-requisitos:</b> ${no.noPreRequisitos.length ? no.noPreRequisitos.map(rel).join("") : "Nenhum"}</div>
      <div class="rel-row"><b>Libera:</b> ${libera.length ? libera.map(rel).join("") : "Nenhuma (fim da cadeia)"}</div>
    </div>
    <div class="insp-actions">
      <button type="button" class="${ativoFeita ? "ativo-ConcluidaConfirmada" : ""}" data-est="ConcluidaConfirmada">Já concluí</button>
      <button type="button" class="${ativoCurs ? "ativo-EmAndamento" : ""}" data-est="EmAndamento">Estou cursando</button>
      <button type="button" class="${ativoRep ? "ativo-Reprovada" : ""}" data-est="Reprovada">Reprovei</button>
      <button type="button" class="${!ativoFeita && !ativoCurs && !ativoRep ? "ativo-Pendente" : ""}" data-est="Pendente">Ainda não</button>
    </div>`;

  $("insp-fechar").onclick = () => selecionar(null);
  box.querySelectorAll(".rel").forEach(b => b.onclick = () => {
    if (modelo.mapa[b.dataset.id]) selecionar(b.dataset.id);
    else mostrarToast("Alterne para 'Todas do curso' para inspecionar esta disciplina no quadro.");
  });
  box.querySelectorAll(".insp-actions button").forEach(b => b.onclick = () => marcar(no.noId, b.dataset.est));
}

// ───────── Editor Interativo de Matérias ─────────
function abrirEditorMaterias() {
  esconderTooltip();
  $("editor-backdrop").classList.add("open");
  renderizarListaEditor();
  setTimeout(() => $("editor-search").focus(), 40);
}

function fecharEditorMaterias() {
  $("editor-backdrop").classList.remove("open");
}

function definirFiltroEditor(f) {
  filtroEditor = f;
  document.querySelectorAll("#editor-stat-cards .stat-card").forEach(btn => {
    btn.classList.toggle("active", btn.dataset.filtro === f);
  });
  renderizarListaEditor();
}

function definirSemestreEditor(s) {
  filtroSemestreEditor = s;
  renderizarListaEditor();
}

function alternarRapidoMateria(id, estaFeita) {
  marcar(id, estaFeita ? "Pendente" : "ConcluidaConfirmada");
}

function renderizarListaEditor() {
  if (!estado || !estado.respNos) return;
  const todos = estado.respNos;
  const base = estado.respSemestreRef;

  // Atualiza painel de estatísticas e progresso
  const total = todos.length || 1;
  const concluidas = todos.filter(ehConcluida);
  const cursando = todos.filter(n => n.noEstadoAtual === "EmAndamento");
  const reprovadas = todos.filter(n => n.noEstadoAtual === "Reprovada");
  const pendentes = todos.filter(n => !ehConcluida(n) && n.noEstadoAtual !== "EmAndamento" && n.noEstadoAtual !== "Reprovada");

  const horasFeitas = concluidas.reduce((s, n) => s + n.noCargaHoraria, 0);
  const horasTotais = todos.reduce((s, n) => s + n.noCargaHoraria, 0);
  const pct = Math.round((concluidas.length / total) * 100);

  $("editor-progress-label").textContent = `${pct}% concluído (${concluidas.length} de ${todos.length} matérias)`;
  $("editor-progress-hours").textContent = `${horasFeitas}h / ${horasTotais}h`;
  $("editor-progress-fill").style.width = `${pct}%`;

  $("stat-todas").textContent = todos.length;
  $("stat-concluidas").textContent = concluidas.length;
  $("stat-cursando").textContent = cursando.length;
  $("stat-reprovadas").textContent = reprovadas.length;
  $("stat-pendentes").textContent = pendentes.length;

  // Atalho inteligente para concluir anteriores ao semestre base
  const btnBulk = $("btn-bulk-anteriores");
  const anterioresPendentes = todos.filter(n => n.noSemestre < base && !ehConcluida(n));
  if (base > 1 && anterioresPendentes.length > 0) {
    btnBulk.style.display = "inline-flex";
    btnBulk.textContent = `Concluir ${anterioresPendentes.length} anterior(es) ao ${base}º sem.`;
  } else {
    btnBulk.style.display = "none";
  }

  // Pílulas de navegação rápida por semestre
  const todosSems = [...new Set(todos.map(n => n.noSemestre))].sort((a, b) => a - b);
  const pillsHtml = [
    `<button type="button" class="sem-pill ${filtroSemestreEditor === "todos" ? "active" : ""}" onclick="definirSemestreEditor('todos')">Todos os períodos</button>`,
    `<button type="button" class="sem-pill ${filtroSemestreEditor === "tcc" ? "active" : ""}" onclick="definirSemestreEditor('tcc')">Cadeia do TCC</button>`,
    ...todosSems.map(s => {
      const doSem = todos.filter(n => n.noSemestre === s);
      const semOk = doSem.length > 0 && doSem.every(ehConcluida);
      const ativo = String(filtroSemestreEditor) === String(s);
      return `<button type="button" class="sem-pill ${semOk ? "complete" : ""} ${ativo ? "active" : ""}" onclick="definirSemestreEditor(${s})">${s}º sem.${semOk ? " ✓" : ""}</button>`;
    })
  ].join("");
  $("editor-sem-pills").innerHTML = pillsHtml;

  const container = $("editor-list");
  const termo = ($("editor-search").value || "").trim().toLowerCase();

  const filtradas = todos.filter(n => {
    if (termo && !n.noNome.toLowerCase().includes(termo) && !n.noId.toLowerCase().includes(termo)) return false;
    if (filtroSemestreEditor === "tcc" && !n.noNoCaminhoTCC) return false;
    if (typeof filtroSemestreEditor === "number" && n.noSemestre !== filtroSemestreEditor) return false;

    if (filtroEditor === "concluidas") return ehConcluida(n);
    if (filtroEditor === "cursando") return n.noEstadoAtual === "EmAndamento";
    if (filtroEditor === "reprovadas") return n.noEstadoAtual === "Reprovada";
    if (filtroEditor === "pendentes") return !ehConcluida(n) && n.noEstadoAtual !== "EmAndamento";
    return true;
  });

  if (filtradas.length === 0) {
    container.innerHTML = `<div class="status-line">Nenhuma matéria encontrada com os filtros atuais.</div>`;
    return;
  }

  const porSem = {};
  filtradas.forEach(n => {
    (porSem[n.noSemestre] = porSem[n.noSemestre] || []).push(n);
  });

  const sems = Object.keys(porSem).map(Number).sort((a, b) => a - b);
  container.innerHTML = sems.map(s => {
    const lista = porSem[s].slice().sort((a, b) => a.noNome.localeCompare(b.noNome));
    const idsSem = lista.map(x => x.noId);
    const qtdFeitasSem = lista.filter(ehConcluida).length;
    const todasFeitas = qtdFeitasSem === lista.length;

    const itensHtml = lista.map(n => {
      const est = n.noEstadoAtual;
      const doneConf = est === "ConcluidaConfirmada" || est === "Dispensada";
      const doneSup = est === "ConcluidaPorSuposicao";
      const curs = est === "EmAndamento";
      const rep = est === "Reprovada";
      const pend = !doneConf && !doneSup && !curs && !rep;
      const feita = doneConf || doneSup;

      const rowCls = doneConf ? "row-done" : (doneSup ? "row-assumed" : (curs ? "row-curs" : (rep ? "row-rep" : "row-pend")));
      const badgeTcc = n.noNoCaminhoTCC
        ? `<span class="tag-curso" style="color:var(--accent-blue); border-color:var(--accent-blue-border); background:var(--accent-blue-soft);">TCC</span>`
        : "";
      const badgeCrit = (!feita && modelo && modelo.critico.has(n.noId))
        ? `<span class="tag-gargalo" style="font-size:9px; background:#fef3c7; border:1px solid #fde68a; border-radius:4px; padding:0 5px;">gargalo</span>`
        : "";
      const badgeSemMin = n.noSemestreMinimo
        ? `<span class="tag-curso">mín. ${n.noSemestreMinimo}º sem.</span>`
        : "";
      const badgeSup = doneSup
        ? `<button type="button" class="quick-confirm-btn" onclick="event.stopPropagation(); marcar('${n.noId}', 'ConcluidaConfirmada')" title="Confirmar que você realmente já cursou">suposição • confirmar ✓</button>`
        : "";

      const metaPartes = [
        esc(n.noId),
        `${n.noCargaHoraria}h`,
        n.noPreRequisitos.length ? `${n.noPreRequisitos.length} pré-req.` : "sem pré-req.",
        !feita && n.noSemestrePlanejado ? `prevista p/ ${n.noSemestrePlanejado}º sem.` : null
      ].filter(Boolean);

      return `
        <div class="editor-item ${rowCls}">
          <div class="editor-item-info editor-item-clickable" onclick="alternarRapidoMateria('${n.noId}', ${feita})" title="Clique para alternar entre Concluída e Pendente">
            <div class="editor-item-name">
              <span class="editor-item-name-text">${esc(n.noNome)}</span>
              ${badgeTcc}
              ${badgeCrit}
              ${badgeSemMin}
              ${badgeSup}
            </div>
            <div class="editor-item-meta">${metaPartes.join(" • ")}</div>
          </div>
          <div class="segmented-group">
            <button type="button" class="st-btn ${doneConf ? "on-done" : (doneSup ? "on-assumed" : "")}" onclick="marcar('${n.noId}', 'ConcluidaConfirmada')">&#10003; Concluída</button>
            <button type="button" class="st-btn ${curs ? "on-curs" : ""}" onclick="marcar('${n.noId}', 'EmAndamento')">&#9719; Cursando</button>
            <button type="button" class="st-btn ${rep ? "on-rep" : ""}" onclick="marcar('${n.noId}', 'Reprovada')">&#10005; Reprovada</button>
            <button type="button" class="st-btn ${pend ? "on-pend" : ""}" onclick="marcar('${n.noId}', 'Pendente')">&#9675; Pendente</button>
          </div>
        </div>`;
    }).join("");

    return `
      <div class="editor-sem-group">
        <div class="editor-sem-head">
          <div class="editor-sem-title-wrap">
            <span class="editor-sem-title">${s}º Semestre</span>
            <span class="sem-count-pill ${todasFeitas ? "all-done" : ""}">${qtdFeitasSem}/${lista.length} concluídas</span>
          </div>
          <div class="editor-sem-actions">
            ${!todasFeitas
              ? `<button type="button" class="ok-soft btn-xs" onclick='marcarLote(${JSON.stringify(idsSem)}, "ConcluidaConfirmada")'>&#10003; Concluir semestre</button>`
              : `<button type="button" class="secondary btn-xs" onclick='marcarLote(${JSON.stringify(idsSem)}, "Pendente")'>Limpar semestre</button>`}
          </div>
        </div>
        <div class="editor-cards-wrap">${itensHtml}</div>
      </div>`;
  }).join("");
}

// ───────── Eventos ─────────
$("ppc-select").addEventListener("change", () => recalcular(false, true));
$("semestre-ref").addEventListener("change", () => recalcular(false, true));
$("horas").addEventListener("input", () => { clearTimeout(debounceHoras); debounceHoras = setTimeout(() => recalcular(true, false), 500); });
$("horas").addEventListener("change", () => { clearTimeout(debounceHoras); recalcular(true, false); });
document.addEventListener("keydown", e => {
  if (e.key === "Escape") {
    if ($("editor-backdrop").classList.contains("open")) fecharEditorMaterias();
    else selecionar(null);
  }
});

(async function iniciar() {
  if (await chamar("/api/estado")) await recalcular(false, true);
})();