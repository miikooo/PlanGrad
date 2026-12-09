const OPTATIVAS_BCC = [{"id":"CCB0950","nome":"Análise de Algoritmos","pre":["CCB0901","CCB0921"],"area":""},{"id":"CCB0951","nome":"Arquitetura de Software","pre":["CCB0923","CCB0927"],"area":""},{"id":"CCB0952","nome":"Automação Industrial","pre":[],"area":"bee"},{"id":"CCB0953","nome":"Banco de Dados II","pre":["CCB0939"],"area":""},{"id":"CCB0954","nome":"Cálculo Diferencial e Integral IV","pre":["CCB0931"],"area":"bee"},{"id":"CCB0955","nome":"Circuitos Programáveis","pre":[],"area":"bee"},{"id":"CCB0956","nome":"Controle I","pre":[],"area":"bee"},{"id":"CCB0957","nome":"Controle II","pre":["CCB0956"],"area":"bee"},{"id":"CCB0958","nome":"Desenvolvimento para Dispositivos Móveis","pre":["CCB0901","CCB0915"],"area":""},{"id":"CCB0959","nome":"Desenvolvimento Web II","pre":["CCB0910"],"area":""},{"id":"CCB0960","nome":"Dispositivos Eletrônicos I","pre":[],"area":"bee"},{"id":"CCB0961","nome":"Dispositivos Eletrônicos II","pre":["CCB0960"],"area":"bee"},{"id":"CCB0962","nome":"Eletromagnetismo","pre":["CCB0931","CCB0971"],"area":"bee"},{"id":"CCB0963","nome":"Eletrônica Básica","pre":[],"area":""},{"id":"CCB0964","nome":"Engenharia de Software II","pre":["CCB0927"],"area":""},{"id":"CCB0965","nome":"Equações Diferenciais Ordinárias","pre":["CCB0925"],"area":""},{"id":"CCB0966","nome":"Espanhol Básico","pre":[],"area":""},{"id":"CCB0967","nome":"Estruturas Algébricas I","pre":["CCB0912"],"area":""},{"id":"CCB0968","nome":"Estruturas Algébricas II","pre":["CCB0912"],"area":""},{"id":"CCB0969","nome":"Estruturas de Arquivos","pre":["CCB0928"],"area":""},{"id":"CCB0970","nome":"Física I","pre":["CCB0913"],"area":"bee"},{"id":"CCB0971","nome":"Física II","pre":["CCB0970"],"area":"bee"},{"id":"CCB0972","nome":"Gerência de Redes","pre":["CCB0935"],"area":""},{"id":"CCB0973","nome":"Gestão de Equipes","pre":[],"area":""},{"id":"CCB0974","nome":"Gestão de Projetos de TI","pre":[],"area":""},{"id":"CCB0975","nome":"Gestão de Tecnologia da Informação","pre":[],"area":""},{"id":"CCB0976","nome":"Informática na Educação","pre":[],"area":""},{"id":"CCB0977","nome":"Inglês Básico III","pre":["CCB0920"],"area":""},{"id":"CCB0978","nome":"Inglês Aplicado","pre":["CCB0977"],"area":""},{"id":"CCB0979","nome":"Inteligência Artificial","pre":["CCB0912","CCB0932"],"area":""},{"id":"CCB0980","nome":"Interação Humano Computador","pre":[],"area":""},{"id":"CCB0981","nome":"Internet das Coisas","pre":["CCB0935"],"area":""},{"id":"CCB0982","nome":"Introdução às Telecomunicações","pre":["CCB0962"],"area":"bee"},{"id":"CCB0983","nome":"Jogo, Brinquedo e Brincadeira","pre":[],"area":"lpc"},{"id":"CCB0984","nome":"Libras","pre":[],"area":"lpc"},{"id":"CCB0985","nome":"Métodos Formais","pre":["CCB0929"],"area":""},{"id":"CCB0986","nome":"Microcontroladores","pre":["CCB0901"],"area":"bee"},{"id":"CCB0987","nome":"Modelagem Matemática","pre":["CCB0931","CCB0932"],"area":""},{"id":"CCB0988","nome":"Padrões de Projeto","pre":["CCB0923"],"area":""},{"id":"CCB0989","nome":"Pesquisa Operacional","pre":["CCB0901","CCB0916"],"area":""},{"id":"CCB0990","nome":"Processamento Digital de Imagens","pre":["CCB0901","CCB0954"],"area":""},{"id":"CCB0991","nome":"Processamento Digital de Sinais","pre":["CCB0901","CCB0954"],"area":""},{"id":"CCB0992","nome":"Programação de Alto Desempenho","pre":["CCB0936"],"area":""},{"id":"CCB0993","nome":"Programação de Jogos Digitais","pre":["CCB0901","CCB0925","CCB0970"],"area":""},{"id":"CCB0994","nome":"Relações Interpessoais e Desenvolvimento Humano","pre":[],"area":""},{"id":"CCB0995","nome":"Segurança Computacional","pre":["CCB0901","CCB0930"],"area":""},{"id":"CCB0996","nome":"Sequências e Séries","pre":["CCB0925"],"area":""},{"id":"CCB0997","nome":"Sinais e Sistemas Lineares","pre":["CCB0901","CCB0916","CCB0954"],"area":""},{"id":"CCB0998","nome":"Sistemas Distribuídos","pre":["CCB0935","CCB0936"],"area":""},{"id":"CCB0999","nome":"Sistemas Embarcados","pre":["CCB0935","CCB0936"],"area":""},{"id":"OPT-SOII","nome":"Sistemas Operacionais II","pre":["CCB0936"],"area":""},{"id":"OPT-SWARCH","nome":"Software Architecture","pre":["CCB0920","CCB0923","CCB0927"],"area":""},{"id":"OPT-CONJ","nome":"Teoria dos Conjuntos","pre":["CCB0912"],"area":""},{"id":"OPT-TGA","nome":"Teoria Geral da Administração","pre":[],"area":""},{"id":"OPT-TOPICOS","nome":"Tópicos Especiais em Computação","pre":[],"area":""},{"id":"OPT-VISAO","nome":"Visão Computacional","pre":["CCB0901","CCB0908","CCB0971","CCB0991"],"area":""}];
    const OPT_POR_ID = Object.fromEntries(OPTATIVAS_BCC.map(o => [o.id, o]));
    const PPC_COM_OPTATIVAS = "IFC-BLU-BCC-2023";
    const N_SLOTS = 5;
    const SEM_OPT = [6, 7, 7, 8, 8];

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
    let modoConexoes = null;
    const preferenciasConexoes = { tcc: true, curso: false, optativas: false };
    let toastTimer = null;
    let debounceRecalc = null;
    let dicaFechada = true;

    let vista = "tcc";
    let ctl = { sem: 1, horas: 420 };
    let opt = { ligado: false, slots: Array.from({ length: N_SLOTS }, () => ({ escolha: null, feita: false, adiada: false })) };
    let movidos = [];
    let ajustes = new Map();
    let planoBase = null;
    let ppcAjustes = null;
    let suprimirClique = 0;

    let zoomLevel = 1;
    let panX = 24;
    let panY = 16;

    let CARD_W = 212;
    const mobile = matchMedia("(max-width: 760px)");
    const CARD_H = 88;
    const COL_GAP = 64;
    document.documentElement.style.setProperty("--lane-gap", COL_GAP + "px");
    const ROW_GAP = 16;
    const BOARD_PAD_X = 36;
    const BOARD_TOP_H = 88;
    const BOARD_PAD_Y = 36;
    const MAX_LINHAS_CONCLUIDAS = 10;
    const SEM_MIN = 1, SEM_MAX = 30, H_MIN = 60, H_MAX = 600, H_PASSO = 30;

    const $ = id => document.getElementById(id);
    const esc = s => String(s).replace(/[&<>"']/g, c => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c]));
    const norm = s => s.normalize("NFD").replace(/[\u0300-\u036f]/g, "").toLowerCase();
    const ehConcluida = n => n.noCategoria === "cumprida" || n.noCategoria === "suposicao";
    const optAtiva = () => estado && estado.respPPCAtivo.ppcId === PPC_COM_OPTATIVAS;

    function aplicarCamera() {
      if (mobile.matches) return;
      const stage = document.getElementById("canvas-stage");
      const board = document.getElementById("board-area");
      stage.style.transform = `translate3d(${panX}px, ${panY}px, 0) scale(${zoomLevel})`;
      document.getElementById("zoom-indicator").textContent = `${Math.round(zoomLevel * 100)}%`;

      const step = 24 * zoomLevel;
      board.style.backgroundSize = `${step}px ${step}px`;
      board.style.backgroundPosition = `${panX}px ${panY}px`;
    }

    function ajustarZoom(delta) {
      const board = document.getElementById("board-area");
      const cx = board.clientWidth / 2;
      const cy = board.clientHeight / 2;
      zoomNoPonto(cx, cy, zoomLevel + delta);
    }

    function zoomNoPonto(screenX, screenY, novoZoom) {
      const clamped = Math.min(2.2, Math.max(0.12, Number(novoZoom.toFixed(3))));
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
      if (mobile.matches) return;
      const board = $("board-area");
      const pad = 20;
      const w = Math.max(1, layoutBounds.width);
      const h = Math.max(1, layoutBounds.height);
      const availW = Math.max(1, board.clientWidth - 2 * pad);
      const availH = Math.max(1, board.clientHeight - 2 * pad - 60);
      zoomLevel = Math.min(1, availW / w, availH / h);
      panX = (board.clientWidth - w * zoomLevel) / 2;
      panY = pad;
      aplicarCamera();
    }

    function enquadrarLeitura() {
      if (mobile.matches) return;
      enquadrarGrafo();
      if (zoomLevel < 0.72) {
        zoomLevel = 0.85;
        panX = 12;
        panY = 12;
        aplicarCamera();
      }
    }

    function centralizarGrafo() {
      const board = document.getElementById("board-area");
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
      const board = document.getElementById("board-area");
      let panning = false;
      let startX = 0;
      let startY = 0;

      board.addEventListener("wheel", e => {
        if (mobile.matches || e.target.closest("#inspector, .board-toolbar, #dica")) return;
        e.preventDefault();
        const rect = board.getBoundingClientRect();
        const mx = e.clientX - rect.left;
        const my = e.clientY - rect.top;
        const fator = e.deltaY < 0 ? 1.1 : 0.91;
        zoomNoPonto(mx, my, zoomLevel * fator);
      }, { passive: false });

      board.addEventListener("pointerdown", e => {
        if (mobile.matches) return;
        if (
          e.target.closest(".node-card") ||
          e.target.closest("#inspector") ||
          e.target.closest(".board-toolbar") ||
          e.target.closest("#dica") || e.button !== 0
        ) return;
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

      const pararPan = () => { panning = false; board.classList.remove("panning"); };
      window.addEventListener("pointerup", pararPan);
      window.addEventListener("pointercancel", pararPan);
      window.addEventListener("blur", pararPan);
    })();

    function alternarSidebar() {
      document.getElementById("sidebar").classList.toggle("collapsed");
    }

    function alternarLegenda() {
      document.getElementById("legend-popover").classList.toggle("open");
    }

    document.addEventListener("click", e => {
      const pop = document.getElementById("legend-popover");
      if (pop.classList.contains("open") && !e.target.closest(".header-right")) {
        pop.classList.remove("open");
      }
    });

    function mostrarToast(texto) {
      const el = document.getElementById("toast");
      el.textContent = texto;
      el.classList.add("show");
      if (toastTimer) clearTimeout(toastTimer);
      toastTimer = setTimeout(() => el.classList.remove("show"), 3000);
    }
    let camTimer = null;
    function cancelarAnimacaoCamera() {
      clearTimeout(camTimer);
      $("canvas-stage").style.transition = "none";
    }
    function animarCamera(fn) {
      const st = $("canvas-stage");
      st.style.transition = "transform .6s cubic-bezier(.22,.8,.3,1)";
      fn();
      clearTimeout(camTimer);
      camTimer = setTimeout(() => { st.style.transition = ""; }, 700);
    }
    const tipEl = $("tip");
    let tipAlvo = null, tipTimer = null;
    function esconderTip() { clearTimeout(tipTimer); tipAlvo = null; tipEl.classList.remove("show"); }
    function mostrarTip(el) {
      tipEl.innerHTML = el.dataset.tip;
      const r = el.getBoundingClientRect();
      tipEl.style.left = "0px"; tipEl.style.top = "0px";
      const w = tipEl.offsetWidth, h = tipEl.offsetHeight;
      const x = Math.min(window.innerWidth - w - 8, Math.max(8, r.left + r.width / 2 - w / 2));
      let y = r.bottom + 8;
      if (y + h > window.innerHeight - 8) y = Math.max(8, r.top - h - 8);
      tipEl.style.left = x + "px"; tipEl.style.top = y + "px";
      tipEl.classList.add("show");
    }
    document.addEventListener("pointerover", e => {
      const t = e.target.closest ? e.target.closest("[data-tip]") : null;
      if (!t) { esconderTip(); return; }
      if (t === tipAlvo) return;
      esconderTip();
      tipAlvo = t;
      tipTimer = setTimeout(() => mostrarTip(t), 280);
    });
    document.addEventListener("pointerdown", esconderTip);
    document.addEventListener("wheel", esconderTip, { passive: true });
    async function chamar(url, corpo, opcoes) {
      try {
        const res = await fetch(url, corpo === undefined ? undefined : {
          method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify(corpo)
        });
        if (!res.ok) throw new Error("HTTP " + res.status);
        estado = await res.json();
        renderizar(opcoes || {});
        return true;
      } catch (e) {
        mostrarToast("Não consegui falar com o servidor (" + e.message + "). Ele está rodando?");
        return false;
      }
    }

    async function recalcular(resetar = false) {
      selecionadoId = null;
      $("inspector").style.display = "none";
      await chamar("/api/configurar", {
        reqPPCId: $("ppc-select").value || null,
        reqSemestreRef: ctl.sem,
        reqLimiteHoras: ctl.horas,
        reqModoOferta: "par_impar",
        reqResetar: resetar === true
      }, { reenquadrar: true });
    }
    function agendarRecalculo() { clearTimeout(debounceRecalc); debounceRecalc = setTimeout(recalcular, 380); }

    async function resetarTudo() {
      ajustes.clear();
      opt.slots.forEach(s => { s.escolha = null; s.feita = false; s.adiada = false; });
      await recalcular(true);

    }

    function mudarVista(v) {
      if (vista === v) return;
      vista = v;
      selecionadoId = null;
      renderizar({ reenquadrar: true });
    }

    function nomeDe(id) { const n = (modelo && modelo.porId[id]) || null; return n ? n.noNome : id; }

    const requisitosAtivos = n => [...new Set((n.noPreRequisitos || []).filter(p => !(n.noQuebras || []).includes(p)))];

    async function marcar(id, novoEstado) {
      movidos = [id];
      if (!(await chamar("/api/editar", { reqCodigo: id, reqEstado: novoEstado }))) { movidos = []; return; }

    }

    async function marcarQuebra(id, pre, ativa) {
      movidos = [id];
      if (await chamar("/api/quebra", { reqDisciplinaQuebra: id, reqPreRequisitoQuebra: pre, reqQuebraAtiva: ativa }, { reenquadrar: true })) {

      }
    }

    function descreverMovimento(id) {
      const n = modelo.porId[id];
      if (!n) return "";
      if (ehConcluida(n)) return `${n.noNome} foi para Concluídas`;
      if (n.noCategoria === "cursando") return `${n.noNome} está em andamento`;
      return n.noSemestrePlanejado != null
        ? `${n.noNome} voltou para o ${n.noSemestrePlanejado}º semestre`
        : `${n.noNome} voltou a pendente`;
    }

    function alternarConcluida(id) {
      const n = modelo.mapa[id];
      if (!n) return;
      if (n.opt) {
        if (!opt.slots[n.slotIdx].escolha) { selecionar(id); return; }
        opt.slots[n.slotIdx].feita = !opt.slots[n.slotIdx].feita;
        opt.slots[n.slotIdx].adiada = !opt.slots[n.slotIdx].feita;
        movidos = [id];
        renderizar({});

        return;
      }
      marcar(id, ehConcluida(n) ? "Pendente" : "ConcluidaConfirmada");
    }

    function fecharDica() { dicaFechada = true; $("dica").style.display = "none"; }
    function podeMover(n) {
      return n && !ehConcluida(n) && n.noEstadoAtual !== "EmAndamento";
    }

    function ofertaValida(n, sem, modo = estado?.respModoOferta) {
      if (n.opt || modo === "adiantamento") return true;
      const oferta = n.noOferta || (n.noSemestre % 2 ? "impares" : "pares");
      if (oferta === "impares") return sem % 2 === 1;
      if (oferta === "pares") return sem % 2 === 0;
      if (oferta === "especifica") return (n.noOfertaEspecifica || []).includes(sem);
      return true;
    }

    function etapasVinculadas(plano) {
      const ids = plano.etapas || [];
      return plano.modo !== "adiantamento" && ids.length === 2 && ids.every(id => podeMover(plano.porId[id])) ? ids : [];
    }

    function candidatoMovimento(plano, preferencias, id, sem) {
      const candidato = new Map(preferencias);
      const etapas = etapasVinculadas(plano);
      if (etapas.includes(id)) {
        if (sem == null) etapas.forEach(e => candidato.delete(e));
        else {
          const inicio = Number(sem) - etapas.indexOf(id);
          etapas.forEach((e,i) => candidato.set(e,inicio+i));
        }
      } else if (sem == null) candidato.delete(id);
      else candidato.set(id,Number(sem));
      return candidato;
    }

    function validarAjustes(plano, preferencias) {
      const { porId, base, limite } = plano;
      const periodos = Object.fromEntries(Object.values(porId).map(n => [n.noId, n.noSemestrePlanejado]));
      const originais = { ...periodos };
      const ativos = [...preferencias].filter(([id]) => porId[id]);
      for (const [id, sem] of ativos) {
        const n = porId[id];
        if (!podeMover(n)) return `${n.noNome}: situação acadêmica fixa.`;
        const minimo = Math.max(base + Number(!!n.noAdiadaManualmente), n.noSemestreMinimo || n.noSemestre);
        if (!Number.isInteger(sem) || sem < minimo || sem > Math.max(SEM_MAX, base + 24)) return `${n.noNome}: a partir do ${minimo}º semestre.`;
        if (!ofertaValida(n, sem, plano.modo)) return `${n.noNome}: sem oferta regular no ${sem}º semestre.`;
        periodos[id] = sem;
      }
      const etapas = etapasVinculadas(plano);
      if (etapas.length && etapas.some(id => preferencias.has(id))) {
        const [projeto,tcc] = etapas.map(id => periodos[id]);
        if (projeto == null || tcc !== projeto + 1 || projeto % 2 !== 1) return "Projeto e TCC: dois semestres consecutivos do mesmo ano.";
      }
      const mudados = new Set(ativos.filter(([id]) => periodos[id] !== originais[id]).map(([id]) => id));
      const horas = {}, anteriores = {};
      for (const n of Object.values(porId)) {
        if (ehConcluida(n)) continue;
        const id = n.noId, sem = periodos[id], ant = originais[id];
        if (sem != null) horas[sem] = (horas[sem] || 0) + n.noCargaHoraria;
        if (ant != null) anteriores[ant] = (anteriores[ant] || 0) + n.noCargaHoraria;
        if (sem == null || (!mudados.has(id) && !requisitosAtivos(n).some(p => mudados.has(p)))) continue;
        if (n.noEstadoAtual === "EmAndamento") continue;
        for (const req of requisitosAtivos(n)) {
          const pre = porId[req];
          if (pre && (ehConcluida(pre) || (periodos[req] != null && periodos[req] < sem))) continue;
          return `${n.noNome}: requer ${pre?.noNome || OPT_POR_ID[req]?.nome || req} antes do ${sem}º semestre.`;
        }
      }
      for (const [sem, h] of Object.entries(horas)) {
        if (h > limite && h > (anteriores[sem] || 0)) return `${sem}º semestre: ${h}h excedem o limite de ${limite}h.`;
      }
      return null;
    }

    function moverDisciplina(id, sem) {
      if (!planoBase || !podeMover(modelo?.porId[id])) return false;
      const candidato = candidatoMovimento(planoBase, ajustes, id, sem);
      const erro = validarAjustes(planoBase, candidato);
      if (erro) { mostrarToast(erro); return false; }
      ajustes = candidato;
      renderizar({});
      return true;
    }

    function analisar(est) {
      const base = est.respSemestreRef, limite = est.respLimiteHoras;
      const todas = vista === "curso";

      const nos = est.respNos.map(n => ({ ...n, noSemestrePlanejado: n.noSemestrePlanejadoCurso }));
      const porId = Object.fromEntries(nos.map(n => [n.noId, n]));
      const cadeia = nos.filter(n => n.noNoCaminhoTCC);
      const mostradas = (todas ? nos : cadeia).slice();
      const emMostradas = new Set(mostradas.map(n => n.noId));
      const carga = {};
      const somar = (s, h) => { carga[s] = (carga[s] || 0) + h; };
      nos.forEach(n => { if (!ehConcluida(n) && n.noSemestrePlanejado != null) somar(n.noSemestrePlanejado, n.noCargaHoraria); });

      const slotsPorId = {};
      const semDe = id => {
        const n = porId[id] || slotsPorId[id];
        if (!n) return null;
        if (ehConcluida(n)) return -1;
        return n.noSemestrePlanejado;
      };
      const agendar = slots => {
        const pendentes = slots.filter(n => !ehConcluida(n));
        const ordem = [], visitados = new Set(), visitando = new Set(), invalidos = new Set();
        const visitar = n => {
          if (visitados.has(n.noId)) return !invalidos.has(n.noId);
          if (visitando.has(n.noId)) return false;
          visitando.add(n.noId);
          const valido = requisitosAtivos(n).every(id => {
            const pre = slotsPorId[id];
            return pre ? ehConcluida(pre) || visitar(pre) : semDe(id) != null;
          });
          visitando.delete(n.noId); visitados.add(n.noId);
          if (valido && n.noCargaHoraria <= limite) ordem.push(n);
          else invalidos.add(n.noId);
          return !invalidos.has(n.noId);
        };
        pendentes.sort((a,b) => Number(!!b.escolha)-Number(!!a.escolha) || a.slotIdx-b.slotIdx).forEach(visitar);
        const inicio = Math.max(base, 6);
        const fimObrig = Math.max(8, base, ...Object.keys(carga).map(Number));
        const buscar = (i, horizonte, falhas) => {
          if (i === ordem.length) return true;
          const n = ordem[i];
          const anteriores = requisitosAtivos(n).map(semDe);
          if (anteriores.some(x => x == null)) return false;
          const min = Math.max(inicio, n.noAdiadaManualmente ? base + 1 : base, 1 + Math.max(-1, ...anteriores));
          const chave = `${i}|${Object.keys(slotsPorId).map(id => slotsPorId[id].noSemestrePlanejado ?? '-').join(',')}|${horizonte}`;
          if (falhas.has(chave)) return false;
          const candidatos = [];
          for (let sem = min; sem <= horizonte; sem++) if ((carga[sem] || 0) + n.noCargaHoraria <= limite) candidatos.push(sem);
          candidatos.sort((a,b) => Math.abs(a-n.noSemestre)-Math.abs(b-n.noSemestre) || a-b);
          for (const sem of candidatos) {
            const anterior = carga[sem] || 0;
            n.noSemestrePlanejado = sem; carga[sem] = anterior + n.noCargaHoraria;
            if (buscar(i+1, horizonte, falhas)) return true;
            n.noSemestrePlanejado = null;
            if (anterior) carga[sem] = anterior; else delete carga[sem];
          }
          falhas.add(chave);
          return false;
        };
        const horas = ordem.reduce((s,n) => s+n.noCargaHoraria, 0);
        for (let h = fimObrig; h <= fimObrig + ordem.length; h++) {
          let saldo = 0;
          for (let sem = inicio; sem <= h; sem++) saldo += Math.max(0, Math.floor((limite-(carga[sem]||0))/60))*60;
          if (saldo >= horas && buscar(0,h,new Set())) break;
        }
      };
      let avisosOpt = [];
      if (opt.ligado && optAtiva()) {
        const eleParaSlot = {};
        opt.slots.forEach((s, i) => { if (s.escolha) eleParaSlot[s.escolha] = "OPT:" + i; });

        const slots = opt.slots.map((s, i) => {
          const e = s.escolha ? OPT_POR_ID[s.escolha] : null;
          const pre = [];
          if (e) e.pre.forEach(p => {
            if (OPT_POR_ID[p]) { if (eleParaSlot[p]) pre.push(eleParaSlot[p]); else { pre.push(p); avisosOpt.push(`${e.nome} precisa de ${OPT_POR_ID[p].nome}`); } }
            else pre.push(p);
          });
          const nodo = {
            noId: "OPT:" + i, noNome: e ? e.nome : `Optativa ${i + 1} · escolher`, noSemestre: SEM_OPT[i], noSemestreMinimo: 6, noCargaHoraria: 60,
            noPreRequisitos: pre, noEstadoAtual: s.feita ? "ConcluidaConfirmada" : "Pendente", noAdiadaManualmente: !!s.adiada,
            noCategoria: s.feita ? "cumprida" : "futuro", noNoCaminhoTCC: false, noSemestrePlanejado: null,
            opt: true, slotIdx: i, escolha: s.escolha, noDetalhe: "", noMotivos: []
          };
          slotsPorId[nodo.noId] = nodo;
          return nodo;
        });
        const addExtra = id => {
          const n = porId[id];
          if (!n || ehConcluida(n) || emMostradas.has(id)) return;
          n.extra = true; emMostradas.add(id);
          requisitosAtivos(n).forEach(addExtra);
          mostradas.push(n);
        };
        slots.forEach(sl => { if (sl.noCategoria !== "cumprida") sl.noPreRequisitos.forEach(p => { if (!p.startsWith("OPT:")) addExtra(p); }); });
        
        agendar(slots);
        mostradas.push(...slots);
      }
      if (ppcAjustes !== est.respPPCAtivo.ppcId) {
        ajustes.clear(); ppcAjustes = est.respPPCAtivo.ppcId;
      }
      const todosNos = { ...porId, ...slotsPorId };
      planoBase = { porId: Object.fromEntries(Object.values(todosNos).map(n => [n.noId, { ...n }])), base, limite, modo: est.respModoOferta, etapas: est.respEtapasTCCIds };
      for (const id of ajustes.keys()) if (todosNos[id] && !podeMover(todosNos[id])) ajustes.delete(id);
      const erroAjuste = validarAjustes(planoBase, ajustes);
      if (erroAjuste) {
        const ativos = [...ajustes].filter(([id]) => todosNos[id]);
        const validos = new Map([...ajustes].filter(([id]) => !todosNos[id]));
        const revisados = new Set();
        for (const [id, sem] of ativos) {
          if (revisados.has(id)) continue;
          const grupo = etapasVinculadas(planoBase);
          const ids = grupo.includes(id) ? grupo : [id];
          ids.forEach(e => revisados.add(e));
          const tentativa = candidatoMovimento(planoBase, validos, id, sem);
          if (!validarAjustes(planoBase, tentativa)) {
            for (const e of ids) if (tentativa.has(e)) validos.set(e,tentativa.get(e));
          }
        }
        ajustes = validos;
        mostrarToast("Ajustes incompatíveis removidos: " + erroAjuste);
      }
      for (const [id, sem] of ajustes) if (todosNos[id]) todosNos[id].noSemestrePlanejado = sem;
      for (const sem of Object.keys(carga)) delete carga[sem];
      Object.values(todosNos).forEach(n => { if (!ehConcluida(n) && n.noSemestrePlanejado != null) somar(n.noSemestrePlanejado, n.noCargaHoraria); });
      const restantes = mostradas.filter(n => !ehConcluida(n));
      const rest = new Set(restantes.map(n => n.noId));
      const mapaVis = Object.fromEntries(mostradas.map(n => [n.noId, n]));
      const prereqs = {}, deps = {};
      restantes.forEach(n => { prereqs[n.noId] = requisitosAtivos(n).filter(p => rest.has(p)); deps[n.noId] = []; });
      restantes.forEach(n => prereqs[n.noId].forEach(p => deps[p].push(n.noId)));
      const anc = {}, desc = {};
      const alcance = (id, adj, memo, caminho = new Set()) => {
        if (memo[id]) return memo[id];
        if (caminho.has(id)) return new Set();
        const prox = new Set(caminho).add(id), resultado = new Set();
        for (const v of adj[id] || []) { if (v === id || prox.has(v)) continue; resultado.add(v); for (const x of alcance(v, adj, memo, prox)) resultado.add(x); }
        return memo[id] = resultado;
      };
      const calcAnc = id => alcance(id, prereqs, anc);
      const calcDesc = id => alcance(id, deps, desc);
      restantes.forEach(n => { calcAnc(n.noId); calcDesc(n.noId); });
      const restTCC = cadeia.filter(n => !ehConcluida(n));
      const setTCC = new Set(restTCC.map(n => n.noId));
      const pC = {}, dC = {};
      restTCC.forEach(n => { pC[n.noId] = requisitosAtivos(n).filter(p => setTCC.has(p)); dC[n.noId] = []; });
      restTCC.forEach(n => pC[n.noId].forEach(p => dC[p].push(n.noId)));
      const up = {}, down = {};
      const profundidade = (id, adj, memo, caminho = new Set()) => {
        if (memo[id] != null) return memo[id];
        if (caminho.has(id)) return 0;
        const prox = new Set(caminho).add(id);
        return memo[id] = 1 + Math.max(0, ...(adj[id] || []).map(v => profundidade(v, adj, memo, prox)));
      };
      const cUp = id => profundidade(id,pC,up);
      const cDown = id => profundidade(id,dC,down);
      restTCC.forEach(n => { cUp(n.noId); cDown(n.noId); });
      const cadeiaMax = restTCC.length ? Math.max(...restTCC.map(n => up[n.noId] + down[n.noId] - 1)) : 0;
      const critico = new Set(restTCC.filter(n => up[n.noId] + down[n.noId] - 1 === cadeiaMax).map(n => n.noId));

      const arestas = [];
      restantes.forEach(v => prereqs[v.noId].forEach(u => {
        const redundante = prereqs[v.noId].some(w => w !== u && anc[w].has(u));
        if (!redundante) arestas.push({ u, v: v.noId, crit: critico.has(u) && critico.has(v.noId) && up[v.noId] === up[u] + 1 });
      }));

      const ultimaEtapa = porId[est.respEtapasTCCIds.at(-1)];
      const tccFim = ultimaEtapa && ehConcluida(ultimaEtapa) ? base : ultimaEtapa?.noSemestrePlanejado ?? null;
      const pendentesCurso = Object.values(todosNos).filter(n => !ehConcluida(n));
      const cursoFim = pendentesCurso.some(n => n.noSemestrePlanejado == null) ? null : Math.max(base, ...pendentesCurso.map(n => n.noSemestrePlanejado));
      const horasRestantes = restTCC.reduce((s, n) => s + n.noCargaHoraria, 0);
      return { todas, porId: { ...porId, ...slotsPorId }, mapa: mapaVis, cadeia, mostradas, restantes, restTCC, prereqs, deps,
               up, down, cadeiaMax, critico, anc, desc, arestas, horasRestantes, carga, cursoFim, tccFim, avisosOpt };
    }
    function preencherControles() {
      const sel = $("ppc-select");
      if (sel.options.length === 0) {
        estado.respPPCsDisponiveis.forEach(p => {
          const o = document.createElement("option");
          o.value = p.ppcId; o.textContent = `${p.ppcCurso} — ${p.ppcVersao}`; sel.appendChild(o);
        });
      }
      sel.value = estado.respPPCAtivo.ppcId;
      sel.style.display = estado.respPPCsDisponiveis.length > 1 ? "block" : "none";
      $("ppc-nome").textContent = `${estado.respPPCAtivo.ppcCurso} • ${estado.respPPCAtivo.ppcVersao}`;
      $("ppc-header-sub").textContent = estado.respPPCAtivo.ppcInstituicao;
      $("sem-valor").textContent = `${ctl.sem}º semestre`;
      $("h-valor").textContent = `${ctl.horas} h`;
      $("tcc-liga").checked = vista === "tcc";
      $("opt-bloco").style.display = optAtiva() ? "block" : "none";
      $("opt-liga").checked = opt.ligado;
    }

    function atualizarProgresso() {
      const conj = (modelo.todas ? modelo.mostradas : modelo.cadeia).filter(n => !n.opt);
      const feitas = conj.filter(ehConcluida);
      const pct = conj.length ? Math.round((feitas.length / conj.length) * 100) : 0;
      $("tcc-progress-text").textContent = `${modelo.todas ? "Curso" : "TCC"}: ${feitas.length}/${conj.length} • ${pct}%`;
      $("tcc-fill").style.width = pct + "%";
    }

    function editou() {
      const base = estado.respSemestreRef;
      return ajustes.size > 0 || (estado.respMarcacoesManuais || 0) > 0 || opt.slots.some(s => s.escolha || s.feita || s.adiada) || estado.respNos.some(n => (n.noQuebras || []).length ||
        ["ConcluidaConfirmada", "EmAndamento", "Dispensada", "Reprovada"].includes(n.noEstadoAtual) ||
        (n.noSemestre < base && n.noEstadoAtual === "Pendente"));
    }

    function renderizarResumo() {
      const m = modelo, el = $("rota-resumo-container");
      const sem = n => n == null ? "—" : `${n}º semestre`;
      const quebras = estado.respNos.reduce((n,d) => n+(d.noQuebras||[]).length,0);
      el.innerHTML = `<div class="res-k">Previsão</div><div class="res-linha">TCC <b>${m.restTCC.length ? sem(m.tccFim) : "Concluído"}</b></div><div class="res-linha">${opt.ligado ? "Grade + optativas" : "Obrigatórias"} <b>${sem(m.cursoFim)}</b></div>${quebras ? `<div class="opt-aviso">${quebras} quebra(s) simulada(s)</div>` : ""}${Object.values(m.carga).some(h=>h>estado.respLimiteHoras) ? '<div class="opt-aviso">Carga atual acima do limite</div>' : ""}${editou() ? '<button type="button" class="link-btn" id="resetar">Limpar marcações</button>' : ""}`;
      if ($("resetar")) $("resetar").onclick = () => { if (confirm("Limpar as marcações, os ajustes de semestre e as escolhas de optativas?")) resetarTudo(); };
    }

    function renderizarOptResumo() {
      $("opt-resumo").textContent = optAtiva() && opt.ligado ? `${opt.slots.filter(s=>s.escolha).length}/${N_SLOTS} escolhidas` : "";
    }

    function atualizarModoConexoes() {
      const modo = vista === "curso" ? "curso" : opt.ligado && optAtiva() ? "optativas" : "tcc";
      if (modo !== modoConexoes) {
        modoConexoes = modo;
        mostrarConexoes = preferenciasConexoes[modo];
      }
      $("btn-conexoes").classList.toggle("active-tool", mostrarConexoes);
      $("btn-conexoes").setAttribute("aria-pressed", String(mostrarConexoes));
    }

    function alternarConexoes() {
      mostrarConexoes = !mostrarConexoes;
      preferenciasConexoes[modoConexoes] = mostrarConexoes;
      atualizarModoConexoes();
      atualizarDestaque();
    }

    function calcularLayout() {
      const m = modelo;
      const base = estado.respSemestreRef;
      CARD_W = mobile.matches ? Math.max(160,$("board-area").clientWidth-32) : 212;
      const stepX = CARD_W + COL_GAP;
      const stepY = CARD_H + ROW_GAP;
      const lanes = [];
      const porSem = new Map();
      const semPlano = [];
      const ordenar = (a,b) => Number(!!a.opt)-Number(!!b.opt) || a.noSemestre-b.noSemestre || a.noNome.localeCompare(b.noNome,"pt-BR");
      m.mostradas.forEach(n => {
        const sem = ehConcluida(n) ? n.noSemestre : n.noSemestrePlanejado;
        if (sem == null) semPlano.push(n);
        else { if (!porSem.has(sem)) porSem.set(sem,[]); porSem.get(sem).push(n); }
      });
      const ultimo = Math.max(base,8,...porSem.keys());
      for (let sem=1; sem<=ultimo; sem++) {
        const nos = porSem.get(sem)||[];
        const h = m.carga[sem]||0;
        lanes.push({titulo:`${sem}º semestre${sem===base?' · Atual':''}`,sub:sem<base?'Histórico (PPC)':sem===base?`${Object.values(m.porId).filter(n=>n.noEstadoAtual==='EmAndamento' && n.noSemestrePlanejado===base).reduce((s,n)=>s+n.noCargaHoraria,0)}h cursando · ${h}h plano`:`${h} / ${estado.respLimiteHoras} h`,tip:'Carga total de disciplinas planejadas.',nos,tipo:sem===base?'base':'plano',semestre:sem});
      }
      if (semPlano.length) lanes.push({titulo:'Sem previsão',sub:'Requisitos ou carga',tip:'Sem previsão',nos:semPlano,tipo:'pendente'});

      posicoes = {};
      colIdx = {};
      let maxY = BOARD_TOP_H;
      const posicionar = (n, i, y) => {
        posicoes[n.noId] = { x: BOARD_PAD_X + i * stepX, y, colIdx: i };
        colIdx[n.noId] = i;
        maxY = Math.max(maxY, y + CARD_H);
      };
      if (mobile.matches) {
        let y = 8;
        const nav = $("mobile-sem");
        const anterior = nav.value;
        nav.innerHTML = lanes.map((lane,i)=>`<option value="${i}">${esc(lane.titulo)}</option>`).join("");
        nav.value = anterior && Number(anterior)<lanes.length ? anterior : "0";
        const guias = $("lane-guides");
        guias.innerHTML = lanes.map((lane,i) => {
          const top = y;
          y += 52;
          lane.nos.sort(ordenar).forEach(n => { posicoes[n.noId]={x:12,y,colIdx:i};colIdx[n.noId]=i;y+=CARD_H+10; });
          y += 18;
          return `<div class="lane-col" data-semestre="${lane.semestre ?? ""}" style="left:12px;top:${top}px;width:${CARD_W}px;height:${y-top}px"><div class="lane-header ${lane.tipo==='base'?'base-sem':''}">${esc(lane.titulo)}<span class="lane-sub">${esc(lane.sub)}</span></div></div>`;
        }).join("");
        layoutBounds={width:$("board-area").clientWidth,height:y+24};
        for (const el of [guias,$("canvas-stage")]) {el.style.width=layoutBounds.width+"px";el.style.height=layoutBounds.height+"px";}
        return;
      }
      const linha = {};
      lanes.forEach((lane, i) => {
        if (lane.tipo === "feitas") {
          lane.nos.forEach((n, r) => posicionar(n, i, BOARD_TOP_H + r * stepY));
          return;
        }
        const chave = n => {
          const ps = (m.prereqs[n.noId] || []).filter(p => linha[p] !== undefined);
          return ps.length ? ps.reduce((a, p) => a + linha[p], 0) / ps.length : Infinity;
        };
        lane.nos.sort((a, b) => Number(!!a.opt) - Number(!!b.opt) ||
          (m.todas ? 0 : Number(b.noNoCaminhoTCC) - Number(a.noNoCaminhoTCC)) ||
          (chave(a) - chave(b)) || ordenar(a, b));
        lane.nos.forEach((n, r) => {
          const y = BOARD_TOP_H + r * stepY;
          posicionar(n, i, y);
          linha[n.noId] = y;
        });
      });
      layoutBounds = { width: Math.max(BOARD_PAD_X * 2 + CARD_W, BOARD_PAD_X * 2 + lanes.length * stepX - COL_GAP), height: maxY + BOARD_PAD_Y };
      const guias = $("lane-guides");
      guias.style.width = `${layoutBounds.width}px`;
      guias.style.height = `${layoutBounds.height}px`;
      guias.innerHTML = lanes.map((lane, i) => `<div class="lane-col" data-semestre="${lane.semestre ?? ""}" style="left:${BOARD_PAD_X + i * stepX - COL_GAP / 2}px;width:${stepX}px;height:${layoutBounds.height}px;">
        <div class="lane-header ${lane.tipo === "base" ? "base-sem" : ""}" style="width:${CARD_W}px;" data-tip="${esc(lane.tip)}">${esc(lane.titulo)}<span class="lane-sub">${esc(lane.sub || "\u00a0")}</span></div></div>`).join("");
      $("canvas-stage").style.width = `${layoutBounds.width}px`;
      $("canvas-stage").style.height = `${layoutBounds.height}px`;
    }
    function renderizar(op) {
      op = op || {};
      if (!estado || !estado.respNos) return;
      clearTimeout(movidosTimer);
      $("board-area").classList.remove("animando");
      Object.values(elementosCards).forEach(el => el.classList.remove("movido"));
      esconderTip();
      hoverId = null;
      preencherControles();
      modelo = analisar(estado);
      atualizarModoConexoes();
      if (selecionadoId && !modelo.mapa[selecionadoId]) selecionadoId = null;
      atualizarProgresso();
      renderizarResumo();
      renderizarOptResumo();
      calcularLayout();

      const edges = $("edges-layer");
      edges.style.opacity = 1;
      renderizarCards();
      desenharArestas();

      if (op.reenquadrar) { cancelarAnimacaoCamera(); enquadrarLeitura(); }
      renderizarInspetor();
      $("dica").style.display = (!dicaFechada && estado.respIniciado && !selecionadoId) ? "flex" : "none";
      movidos = [];
    }
    let movidosTimer = null;
    function destacarMovidos() {
      if (!movidos.length) return;
      const ids = movidos.filter(id => elementosCards[id]);
      movidos = [];
      if (!ids.length) return;
      const board = $("board-area");

      ids.forEach(id => elementosCards[id].classList.add("movido"));
      const alvo = ids[0];
      const lanes = document.querySelectorAll(".lane-col .lane-header");
      const lane = lanes[colIdx[alvo]];
      if (lane) lane.classList.add("realce");
      revelarCard(alvo);
      clearTimeout(movidosTimer);
      movidosTimer = setTimeout(() => {
        board.classList.remove("animando");
        ids.forEach(id => elementosCards[id] && elementosCards[id].classList.remove("movido"));
        if (lane) lane.classList.remove("realce");
      }, 1700);
    }

    function revelarCard(id) {
      const p = posicoes[id];
      if (!p || mobile.matches) return;
      const W = $("board-area").clientWidth, H = $("board-area").clientHeight;
      const x = panX + p.x * zoomLevel, y = panY + p.y * zoomLevel;
      const w = CARD_W * zoomLevel, h = CARD_H * zoomLevel;
      const mx = 48, topo = 70, fundo = selecionadoId ? 260 : 90;
      let nx = panX, ny = panY;
      if (x < mx) nx += mx - x; else if (x + w > W - mx) nx -= (x + w) - (W - mx);
      if (y < topo) ny += topo - y; else if (y + h > H - fundo) ny -= (y + h) - (H - fundo);
      if (nx !== panX || ny !== panY) animarCamera(() => { panX = nx; panY = ny; aplicarCamera(); });
    }

    function classeEstado(no, base) {
      if (no.opt) return { cat: (no.noCategoria === "cumprida" ? "cat-cumprida" : "cat-futuro") + " opt", dot: "dot-opt", chk: no.noCategoria === "cumprida" ? "done" : "", tip: no.noCategoria === "cumprida" ? "Concluída. Clique para desmarcar." : "Clique para marcar como concluída." };
      if (no.noCategoria === "cumprida") return { cat: "cat-cumprida", dot: "dot-cumprida", chk: "done", tip: "Concluída. Clique para desmarcar." };
      if (no.noCategoria === "suposicao") return { cat: "cat-suposicao", dot: "dot-suposicao", chk: "assumed", tip: "Contada como concluída por estar em semestre anterior ao atual. Clique se você não concluiu." };
      if (no.noEstadoAtual === "Reprovada") return { cat: "cat-reprovada", dot: "dot-reprovada", chk: "", tip: "Reprovada. Clique apenas se já tiver sido aprovada posteriormente." };
      if (no.noCategoria === "cursando") return { cat: "cat-cursando", dot: "dot-cursando", chk: "doing", tip: "Em andamento. Clique para marcar como concluída." };
      if (no.noSemestrePlanejado === base) return { cat: "cat-sugerida", dot: "dot-sugerida", chk: "", tip: "Clique para marcar como concluída." };
      return { cat: "cat-futuro", dot: "dot-futuro", chk: "", tip: "Clique para marcar como concluída." };
    }
    function renderizarCards() {
      const layer = $("nodes-layer");
      const base = estado.respSemestreRef;
      const etapas = new Set(estado.respEtapasTCCIds || []);
      const ids = new Set(modelo.mostradas.map(n => n.noId));

      Object.keys(elementosCards).forEach(id => {
        if (ids.has(id)) return;
        const el = elementosCards[id];
        el.remove();
        delete elementosCards[id];
      });

      modelo.mostradas.forEach(no => {
        const p = posicoes[no.noId];
        if (!p) return;
        let card = elementosCards[no.noId];
        const novo = !card;
        if (novo) {
          card = document.createElement("div");
          card.dataset.id = no.noId;
          card.tabIndex = 0;
          card.style.left = p.x + "px";
          card.style.top = p.y + "px";
          layer.appendChild(card);
          elementosCards[no.noId] = card;
        }
        card.setAttribute("aria-label",no.noNome);
        const st = classeEstado(no, base);
        const feita = ehConcluida(no);
        const crit = modelo.critico.has(no.noId);
        const alvo = etapas.has(no.noId);
        card.className = ["node-card", st.cat, crit ? "critico" : "", alvo ? "tcc-alvo" : "", (!modelo.todas && !no.noNoCaminhoTCC && !no.opt) ? "fora" : "", ""].filter(Boolean).join(" ");
        card.classList.toggle("movel", podeMover(no));
        card.style.width = CARD_W + "px";
        card.style.height = CARD_H + "px";
        if (!novo) { card.style.left = p.x + "px"; card.style.top = p.y + "px"; }

        let tags = "";
        if (no.noEstadoAtual === "Reprovada") tags += `<span class="tag-reprovada">reprovada</span>`;
        if (!tags && no.noSemestrePlanejado === base && !feita && no.noEstadoAtual !== "EmAndamento") tags += `<span class="tag-opt" data-tip="Previsão de matrícula, não confirmação.">sugestão</span>`;
        if (!tags && (no.noQuebras || []).length) tags += `<span class="tag-opt" data-tip="Quebra de requisito simulada">quebra</span>`;
        if (!tags && alvo && !feita) tags += `<span class="tag-tcc" data-tip="<b>Etapa do TCC</b><br>Chegar até aqui é o objetivo da rota.">TCC</span>`;
        else if (!tags && no.opt) tags += `<span class="tag-opt" data-tip="<b>Optativa</b><br>Encaixada no semestre mais leve em que os pré-requisitos já estão cumpridos.">optativa</span>`;
        else if (!tags && no.extra) tags += `<span class="tag-opt" data-tip="Pré-requisito de uma optativa escolhida. Foi incluído para que ela possa ser cursada.">p/ optativa</span>`;

        card.innerHTML = `
          <div class="node-top">
            <span class="node-meta-left"><i class="state-dot ${st.dot}"></i><span>${no.noCargaHoraria}h · ${no.noSemestre}º PPC</span></span>
            <span style="display:flex; gap:5px; align-items:center;">${tags}<button type="button" class="chk ${st.chk}" aria-label="${esc(no.opt && !no.escolha ? "Escolher optativa" : st.tip)}" data-tip="${esc(st.tip)}">${no.opt && !no.escolha ? "+" : st.chk === "done" ? "&#10003;" : st.chk === "assumed" ? "~" : ""}</button></span>
          </div>
          <div class="node-title">${esc(no.noNome)}</div>${podeMover(no) ? `<button type="button" class="drag-handle${ajustes.has(no.noId) ? " fixado" : ""}" aria-label="Mover ${esc(no.noNome)}" title="Mover disciplina">⠿</button>` : ""}`;


      });
      atualizarDestaque();
    }
    (function interacoesCards() {
      const layer = $("nodes-layer");
      layer.addEventListener("click", e => {
        const card = e.target.closest(".node-card");
        if (!card) return;
        e.stopPropagation();
        if (performance.now() < suprimirClique) { e.preventDefault(); return; }
        const id = card.dataset.id;
        if (e.target.closest(".chk")) alternarConcluida(id);
        else selecionar(selecionadoId === id ? null : id);
      });
      layer.addEventListener("keydown", e => {
        if (e.target.matches(".node-card") && (e.key === "Enter" || e.key === " ")) { e.preventDefault(); selecionar(e.target.dataset.id); }
      });
      layer.addEventListener("pointerover", e => {
        const card = e.target.closest(".node-card");
        if (mobile.matches) return;
        const id = card ? card.dataset.id : null;
        if (id !== hoverId) { hoverId = id; atualizarDestaque(); }
      });
      layer.addEventListener("pointerleave", () => { if (hoverId) { hoverId = null; atualizarDestaque(); } });
    })();
    (function interacoesArraste() {
      const layer = $("nodes-layer"), board = $("board-area");
      let drag = null, frame = 0;
      function destino(x, y) {
        const b = board.getBoundingClientRect();
        if (x < b.left || x > b.right || y < b.top || y > b.bottom) return null;
        return [...$("lane-guides").querySelectorAll("[data-semestre]")].find(l => {
          const r = l.getBoundingClientRect();
          return l.dataset.semestre && x >= r.left && x <= r.right && y >= r.top && y <= r.bottom;
        }) || null;
      }
      function destacar() {
        if (!drag?.ativo) return;
        const lane = destino(drag.x, drag.y);
        if (drag.lane !== lane) {
          drag.lane?.classList.remove("drop-alvo");
          lane?.classList.add("drop-alvo");
          drag.lane = lane;
        }
        drag.ghost.style.left = (drag.x - drag.dx) + "px";
        drag.ghost.style.top = (drag.y - drag.dy) + "px";
      }
      function acompanhar() {
        if (!drag?.ativo) return;
        const b = board.getBoundingClientRect();
        const dentro = drag.x >= b.left && drag.x <= b.right && drag.y >= b.top && drag.y <= b.bottom;
        const margem = 48;
        const velocidade = (v, a, z) => v < a + margem ? -Math.min(16, (a + margem - v)/3) : v > z - margem ? Math.min(16, (v - z + margem)/3) : 0;
        if (dentro) {
          if (mobile.matches) board.scrollTop += velocidade(drag.y, b.top, b.bottom);
          else {
            const dx = velocidade(drag.x, b.left, b.right);
            if (dx) { panX -= dx; aplicarCamera(); }
          }
        }
        destacar();
        frame = requestAnimationFrame(acompanhar);
      }
      layer.addEventListener("pointerdown", e => {
        const card = e.target.closest(".node-card.movel");
        if (!card || e.button !== 0 || !e.isPrimary || e.target.closest(".chk") || (mobile.matches && !e.target.closest(".drag-handle"))) return;
        const r = card.getBoundingClientRect();
        drag = { id:card.dataset.id, card, pointer:e.pointerId, x:e.clientX, y:e.clientY, sx:e.clientX, sy:e.clientY, dx:e.clientX-r.left, dy:e.clientY-r.top, r, ativo:false };
        card.setPointerCapture(e.pointerId);
      });
      window.addEventListener("pointermove", e => {
        if (!drag || drag.pointer !== e.pointerId) return;
        drag.x=e.clientX; drag.y=e.clientY;
        if (!drag.ativo && Math.hypot(drag.x-drag.sx,drag.y-drag.sy) < 7) return;
        if (!drag.ativo) {
          drag.ativo=true;
          esconderTip();
          const ghost=drag.card.cloneNode(true);
          ghost.classList.add("drag-ghost"); ghost.removeAttribute("tabindex"); ghost.setAttribute("aria-hidden","true");
          ghost.style.width=drag.r.width+"px"; ghost.style.height=drag.r.height+"px";
          document.body.appendChild(ghost); drag.ghost=ghost;
          drag.card.classList.add("drag-origem");
          acompanhar();
        }
        e.preventDefault(); destacar();
      }, {passive:false});
      function terminar(e, cancelar=false) {
        if (!drag || (e?.pointerId != null && e.pointerId !== drag.pointer)) return;
        const d=drag;
        const alvo=d.ativo && !cancelar ? destino(e.clientX,e.clientY) : null;
        drag=null; cancelAnimationFrame(frame);
        d.lane?.classList.remove("drop-alvo"); d.ghost?.remove(); d.card.classList.remove("drag-origem");
        if (d.card.hasPointerCapture(d.pointer)) d.card.releasePointerCapture(d.pointer);
        if (!d.ativo) return;
        suprimirClique=performance.now()+350;
        if (alvo && Number(alvo.dataset.semestre) !== modelo.porId[d.id]?.noSemestrePlanejado) moverDisciplina(d.id, Number(alvo.dataset.semestre));
      }
      window.addEventListener("pointerup", e=>terminar(e));
      window.addEventListener("pointercancel", e=>terminar(e,true));
      window.addEventListener("blur", ()=>terminar(null,true));
      document.addEventListener("keydown", e=>{ if(e.key==="Escape") terminar(null,true); });
    })();

    function desenharArestas() {
      const svg = $("edges-layer");
      const NS = "http://www.w3.org/2000/svg";
      svg.setAttribute("width", layoutBounds.width);
      svg.setAttribute("height", layoutBounds.height);
      svg.innerHTML = "";
      edgeEls = [];
      if (!modelo || mobile.matches) return;

      const defs = document.createElementNS(NS, "defs");
      [["muted", "#d3cfc4"], ["crit", "#e8b455"], ["anc", "#6f88f3"], ["desc", "#5bbfa5"]].forEach(([id, cor]) => {
        const mk = document.createElementNS(NS, "marker");
        mk.setAttribute("id", "seta-" + id);
        mk.setAttribute("markerWidth", "8"); mk.setAttribute("markerHeight", "8");
        mk.setAttribute("refX", "7"); mk.setAttribute("refY", "4");
        mk.setAttribute("orient", "auto"); mk.setAttribute("markerUnits", "userSpaceOnUse");
        const p = document.createElementNS(NS, "path");
        p.setAttribute("d", "M 1 1 L 7.5 4 L 1 7 Z"); p.setAttribute("fill", cor);
        mk.appendChild(p); defs.appendChild(mk);
      });
      svg.appendChild(defs);

      modelo.arestas.forEach(a => {
        const pu = posicoes[a.u], pv = posicoes[a.v];
        if (!pu || !pv) return;
        const x1 = pu.x + CARD_W, y1 = pu.y + CARD_H / 2, x2 = pv.x - 2, y2 = pv.y + CARD_H / 2;
        const dx = Math.max(20, Math.min(COL_GAP / 2, Math.abs(x2 - x1) * 0.5));
        const path = document.createElementNS(NS, "path");
        if (pv.x <= pu.x) {
          const direita = Math.max(pu.x, pv.x) + CARD_W + 20;
          const destino = pv.x + CARD_W + 2;
          path.setAttribute("d", `M ${x1} ${y1} C ${direita} ${y1}, ${direita} ${y2}, ${destino} ${y2}`);
        } else {
          path.setAttribute("d", `M ${x1} ${y1} C ${x1 + dx} ${y1}, ${x2 - dx} ${y2}, ${x2} ${y2}`);
        }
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
        const n = m.mapa[id];
        el.classList.toggle("dim", !!ativos && !ativos.has(id) && !(n && ehConcluida(n)));
        el.classList.toggle("selecionado", id === selecionadoId);
      });

      edgeEls.forEach(e => {
        let cor = "#d3cfc4", w = 1.2, op = 0.9, mk = "muted";
        if (foco) {
          const noAnc = (e.v === foco || ancs.has(e.v)) && ancs.has(e.u);
          const noDesc = (e.u === foco || descs.has(e.u)) && descs.has(e.v);
          if (noAnc) { cor = "#6f88f3"; w = 2; op = 1; mk = "anc"; }
          else if (noDesc) { cor = "#5bbfa5"; w = 2; op = 1; mk = "desc"; }
          else op = mostrarConexoes ? 0.07 : 0;
        } else if (e.crit) { cor = "#e8b455"; w = 2; op = 1; mk = "crit"; }
        else if (!mostrarConexoes) op = 0;
        else if (e.span > 1) { w = 1; op = 0.45; }
        e.el.setAttribute("stroke", cor);
        e.el.setAttribute("stroke-width", w);
        e.el.setAttribute("opacity", op);
        e.el.setAttribute("marker-end", `url(#seta-${mk})`);
        if (foco && op === 1) e.el.parentNode.appendChild(e.el);
      });
    }

    function selecionar(id) {
      selecionadoId = id && modelo?.mapa[id] ? id : null;
      atualizarDestaque();
      renderizarInspetor();
      $("dica").style.display = (!dicaFechada && estado?.respIniciado && !selecionadoId) ? "flex" : "none";
      if (selecionadoId) { if (mobile.matches) $("sidebar").classList.add("collapsed"); else revelarCard(selecionadoId); }
    }
    function nomesDe(ids) { return ids.map(nomeDe); }

    function controlesMovimento(no) {
      if (!podeMover(no)) return "";
      const base = estado.respSemestreRef;
      const min = Math.max(base + Number(!!no.noAdiadaManualmente), no.noSemestreMinimo || no.noSemestre);
      const fim = Math.max(min, 8, base, ...Object.keys(modelo.carga).map(Number));
      const opcoes = Array.from({length:Math.max(0, Math.min(Math.max(SEM_MAX,base+24),fim+2)-min+1)},(_,i)=>min+i).filter(s=>ofertaValida(no,s));
      return `<div class="ajuste-sem"><label for="mover-sem">Semestre planejado</label><select id="mover-sem"><option value="" ${ajustes.has(no.noId)?"":"selected"}>Automático</option>${opcoes.map(s=>`<option value="${s}" ${ajustes.get(no.noId)===s?"selected":""}>${s}º semestre</option>`).join("")}</select></div>`;
    }

    function ligarMovimento(box,no) {
      const select = box.querySelector("#mover-sem");
      if (select) select.onchange = () => {
        if (!moverDisciplina(no.noId, select.value || null)) select.value = ajustes.get(no.noId) ?? "";
      };
    }

    function renderizarInspetor() {
      const box = $("inspector");
      const no = selecionadoId && modelo && modelo.mapa[selecionadoId];
      if (!no) { box.style.display = "none"; return; }
      return no.opt ? inspetorOptativa(box, no) : inspetorDisciplina(box, no);
    }

    function relBtn(id) {
      const n = modelo.porId[id];
      if (!n) return "";
      const f = ehConcluida(n);
      const clicavel = !!modelo.mapa[id];
      return `<button type="button" class="rel ${f ? "done" : ""}" ${clicavel ? `data-id="${esc(n.noId)}"` : "disabled"}>${f ? "&#10003; " : ""}${esc(n.noNome)}</button>`;
    }

    function inspetorDisciplina(box, no) {
      const m = modelo;
      const feita = ehConcluida(no);
      const crit = m.critico.has(no.noId);
      const fora = !no.noNoCaminhoTCC;

      const porque = feita ? (no.noCategoria === "suposicao" ? "Conclusão presumida" : "Concluída") : no.noCategoria === "cursando" ? "Em andamento" : `${no.noEstadoAtual === "Reprovada" ? "Reprovada · " : no.noAdiadaManualmente ? "Não cursa agora · " : ""}${no.noSemestrePlanejado == null ? "Sem previsão" : `${no.noSemestrePlanejado === estado.respSemestreRef ? "Sugerida" : "Planejada"}: ${no.noSemestrePlanejado}º semestre`}`;

      const libera = Object.values(m.porId).filter(n => requisitosAtivos(n).includes(no.noId)).map(n => n.noId);
      const est = no.noEstadoAtual;
      const ativoFeita = ["ConcluidaConfirmada", "ConcluidaPorSuposicao", "Dispensada"].includes(est);
      const ativoCurs = est === "EmAndamento";
      const etapas = estado.respEtapasTCCIds || [];
      const indiceEtapa = etapas.indexOf(no.noId);
      const quebraveis = no.noPreRequisitos.filter(p => estado.respModoOferta === "adiantamento" || indiceEtapa < 1 || !etapas.slice(0,indiceEtapa).includes(p));

      box.style.display = "block";
      box.innerHTML = `
        <div class="insp-top">
          <div>
            <div class="insp-title">${esc(no.noNome)}</div>
            <div class="insp-badges">
              <span class="insp-chip">${esc(no.noId)}</span>
              <span class="insp-chip">${no.noSemestre}º semestre do PPC · ${no.noCargaHoraria}h</span>
              ${estado.respModoOferta !== "adiantamento" && ["pares","impares"].includes(no.noOferta) ? `<span class="insp-chip">Oferta ${no.noOferta === "pares" ? "par" : "ímpar"}</span>` : ""}
              ${feita ? '<span class="insp-chip ok">Concluída</span>' : ""}
              ${crit ? '<span class="insp-chip crit" data-tip="Está na sequência mais longa de pré-requisitos até o TCC. O atraso pode afetar a previsão do TCC.">Caminho crítico</span>' : ""}
              ${fora ? '<span class="insp-chip">Fora da cadeia do TCC</span>' : ""}
            </div>
          </div>
          <button type="button" class="secondary btn-xs" id="insp-fechar">Fechar</button>
        </div>
        <div class="insp-detail">${esc(porque)}</div>
        ${controlesMovimento(no)}
        <div class="insp-deps">
          <div class="rel-row"><b>Pré-requisitos:</b> ${no.noPreRequisitos.length ? no.noPreRequisitos.map(relBtn).join("") : "Nenhum"}</div>
          <div class="rel-row"><b>Libera:</b> ${libera.length ? libera.map(relBtn).join("") : "Nenhuma disciplina"}</div>
          ${quebraveis.length ? `<div class="quebras-box"><b>Simular quebra de pré-requisito</b><div class="opt-dica">Simulação, sujeita à autorização.</div>${quebraveis.map(p => `<div class="ctrl"><span>${esc(nomeDe(p))}${m.porId[p] && ehConcluida(m.porId[p]) ? " (concluída)" : ""}</span><label class="switch"><input type="checkbox" data-quebra="${esc(p)}" aria-label="Simular quebra de ${esc(nomeDe(p))}" ${(no.noQuebras || []).includes(p) ? "checked" : ""} /><span class="slider"></span></label></div>`).join("")}</div>` : ""}
        </div>
        <div class="insp-actions">
          <button type="button" class="${ativoFeita ? "ativo-ConcluidaConfirmada" : ""}" data-est="ConcluidaConfirmada" data-tip="Registra somente a aprovação desta disciplina; não altera os pré-requisitos.">Já concluí</button>
          <button type="button" class="${ativoCurs ? "ativo-EmAndamento" : ""}" data-est="EmAndamento" data-tip="Você está cursando agora. Ela conta no limite de horas deste semestre e libera as próximas só no semestre seguinte.">Estou cursando</button>
          <button type="button" class="${no.noAdiadaManualmente && est === "Pendente" ? "ativo-Pendente" : ""}" data-est="Pendente" data-tip="Não está cursando neste semestre. Planejar a partir do próximo.">Ainda não</button>
          <button type="button" class="${est === "Reprovada" ? "ativo-Reprovada" : ""}" data-est="Reprovada" data-tip="Registra a reprovação e planeja uma nova tentativa a partir do próximo semestre.">Reprovei</button>
          ${no.noAdiadaManualmente && est === "Pendente" ? '<button type="button" data-est="NaoInformada">Permitir sugestão</button>' : ""}
        </div>`;
      ligarInspetor(box, no);
      ligarMovimento(box,no);
    }

    function ligarInspetor(box, no) {
      $("insp-fechar").onclick = () => selecionar(null);
      box.querySelectorAll(".rel[data-id]").forEach(b => b.onclick = () => selecionar(b.dataset.id));
      box.querySelectorAll(".insp-actions button[data-est]").forEach(b => b.onclick = () => marcar(no.noId, b.dataset.est));
      box.querySelectorAll("[data-quebra]").forEach(b => b.onchange = () => marcarQuebra(no.noId, b.dataset.quebra, b.checked));
    }

    function inspetorOptativa(box, no) {
      const m = modelo;
      const slot = opt.slots[no.slotIdx];
      const e = slot.escolha ? OPT_POR_ID[slot.escolha] : null;
      const feita = slot.feita;
      const sem = no.noSemestrePlanejado;
      const partes = [];
      if (feita) partes.push("Concluída.");
      else if (sem != null) partes.push(`${slot.adiada ? "Não cursa agora · " : ""}${sem === estado.respSemestreRef ? "Sugerida" : "Planejada"}: ${sem}º semestre.`);
      if (!feita && sem == null) partes.push("Sem previsão.");
      if (!e && !feita) partes.push("Selecione uma optativa.");

      box.style.display = "block";
      box.innerHTML = `
        <div class="insp-top">
          <div>
            <div class="insp-title">${esc(no.noNome)}</div>
            <div class="insp-badges">
              <span class="insp-chip">Optativa ${no.slotIdx + 1} de ${N_SLOTS} · ${no.noSemestre}º semestre do PPC · 60h</span>
              ${feita ? '<span class="insp-chip ok">Concluída</span>' : ""}
              ${e && e.area === "bee" ? '<span class="insp-chip">Engenharia Elétrica</span>' : ""}
              ${e && e.area === "lpc" ? '<span class="insp-chip">Pedagogia</span>' : ""}
            </div>
          </div>
          <button type="button" class="secondary btn-xs" id="insp-fechar">Fechar</button>
        </div>
        <div class="insp-detail">${esc(partes.join(" "))}</div>
        ${controlesMovimento(no)}
        ${e && e.pre.length ? `<div class="insp-deps"><div class="rel-row"><b>Pré-requisitos:</b> ${e.pre.map(p => relBtnOpt(p)).join("")}</div></div>` : ""}
        <div class="opt-picker">
          <input type="text" id="opt-busca" placeholder="Buscar optativa" autocomplete="off" />
          <div class="opt-lista" id="opt-lista"></div>
        </div>
        <div class="insp-actions">
          <button type="button" class="${feita ? "ativo-ConcluidaConfirmada" : ""}" id="opt-feita" ${e ? "" : "disabled"} data-tip="Marque se você já cursou esta optativa.">Já concluí</button>
          <button type="button" class="${slot.adiada ? "ativo-Pendente" : ""}" id="opt-pend" data-tip="Não cursa neste semestre. Planejar a partir do próximo.">Ainda não</button>
          ${slot.adiada ? '<button type="button" id="opt-sugerir-vaga">Permitir sugestão</button>' : ""}
          ${e ? '<button type="button" id="opt-limpar" data-tip="Remove a escolha e volta a ser uma optativa em aberto.">Deixar em aberto</button>' : ""}
        </div>`;

      $("insp-fechar").onclick = () => selecionar(null);
      box.querySelectorAll(".rel[data-id]").forEach(b => b.onclick = () => selecionar(b.dataset.id));
      $("opt-feita").onclick = () => { if (!feita) alternarConcluida(no.noId); };
      $("opt-pend").onclick = () => { slot.feita = false; slot.adiada = true; renderizar({}); };
      const sugerir = $("opt-sugerir-vaga");
      if (sugerir) sugerir.onclick = () => { slot.adiada = false; renderizar({}); };
      const lim = $("opt-limpar");
      if (lim) lim.onclick = () => { slot.escolha = null; slot.feita = false; slot.adiada = false; movidos = [no.noId]; renderizar({}); };
      const busca = $("opt-busca");
      busca.oninput = () => listarOptativas(no.slotIdx, busca.value);
      listarOptativas(no.slotIdx, "");
      ligarMovimento(box,no);
    }

    function relBtnOpt(id) {
      const o = OPT_POR_ID[id];
      if (o) {
        const idx = opt.slots.findIndex(s => s.escolha === id);
        const slot = idx < 0 ? null : modelo.mapa["OPT:" + idx];
        if (!slot) return `<span class="rel">${esc(o.nome)}</span>`;
        return `<button type="button" class="rel ${ehConcluida(slot) ? "done" : ""}" data-id="${esc(slot.noId)}">${esc(o.nome)}</button>`;
      }
      const n = modelo.porId[id];
      if (!n) return "";
      const f = ehConcluida(n);
      return `<button type="button" class="rel ${f ? "done" : ""}" ${modelo.mapa[id] ? `data-id="${esc(id)}"` : "disabled"}>${f ? "&#10003; " : ""}${esc(n.noNome)}</button>`;
    }

    function listarOptativas(slotIdx, filtro) {
      const lista = $("opt-lista");
      if (!lista) return;
      const f = norm(filtro.trim());
      const escolhidasOutros = new Set(opt.slots.filter((s, i) => i !== slotIdx && s.escolha).map(s => s.escolha));
      const atual = opt.slots[slotIdx].escolha;
      const itens = OPTATIVAS_BCC.filter(o => !f || norm(o.nome).includes(f)).sort((a, b) => a.nome.localeCompare(b.nome));
      lista.innerHTML = itens.map(o => {
        const faltaOpt = o.pre.filter(p => OPT_POR_ID[p] && !opt.slots.some((s, i) => i !== slotIdx && s.escolha === p));
        const bloq = escolhidasOutros.has(o.id) || faltaOpt.length > 0;
        const pre = o.pre.map(p => OPT_POR_ID[p] ? OPT_POR_ID[p].nome : (modelo.porId[p] ? modelo.porId[p].noNome : p));
        const meta = faltaOpt.length ? `escolha antes: ${OPT_POR_ID[faltaOpt[0]].nome}`
          : escolhidasOutros.has(o.id) ? "já escolhida em outra vaga"
          : pre.length ? "precisa de " + pre.slice(0, 2).join(", ") + (pre.length > 2 ? "…" : "") : "sem pré-requisito";
        return `<button type="button" class="opt-item ${o.id === atual ? "ativo" : ""}" data-id="${esc(o.id)}" ${bloq ? "disabled" : ""}><span>${esc(o.nome)}${o.area ? ` <small>· ${o.area === "bee" ? "Eng. Elétrica" : "Pedagogia"}</small>` : ""}</span><small>${esc(meta)}</small></button>`;
      }).join("") || `<div class="none" style="padding:8px 10px;">Nenhuma optativa encontrada.</div>`;
      lista.querySelectorAll(".opt-item:not([disabled])").forEach(b => b.onclick = () => {
        if (opt.slots[slotIdx].escolha !== b.dataset.id) { opt.slots[slotIdx].feita = false; opt.slots[slotIdx].adiada = false; }
        opt.slots[slotIdx].escolha = b.dataset.id;
        movidos = ["OPT:" + slotIdx];
        renderizar({});
        const n = modelo.mapa["OPT:" + slotIdx];

      });
    }
    function passo(chave, d) {
      if (chave === "sem") ctl.sem = Math.min(SEM_MAX, Math.max(SEM_MIN, ctl.sem + d));
      else ctl.horas = Math.min(H_MAX, Math.max(H_MIN, ctl.horas + d * H_PASSO));
      $("sem-valor").textContent = `${ctl.sem}º semestre`;
      $("h-valor").textContent = `${ctl.horas} h`;
      agendarRecalculo();
    }
    $("mobile-sem").onchange = e => {
      const lane = $("lane-guides").children[Number(e.target.value)];
      if (lane) $("board-area").scrollTop = lane.offsetTop;
    };
    $("btn-sidebar").onclick = alternarSidebar;
    $("btn-legenda").onclick = alternarLegenda;
    $("btn-dica").onclick = fecharDica;
    $("zoom-menos").onclick = () => ajustarZoom(-0.12);
    $("zoom-mais").onclick = () => ajustarZoom(0.12);
    $("zoom-indicator").onclick = resetarZoom100;
    $("zoom-ajustar").onclick = () => { cancelarAnimacaoCamera(); enquadrarGrafo(); };
    $("btn-conexoes").onclick = alternarConexoes;
    $("sem-menos").onclick = () => passo("sem", -1);
    $("sem-mais").onclick = () => passo("sem", 1);
    $("h-menos").onclick = () => passo("horas", -1);
    $("h-mais").onclick = () => passo("horas", 1);
    $("ppc-select").addEventListener("change", recalcular);
    $("tcc-liga").addEventListener("change", e => mudarVista(e.target.checked ? "tcc" : "curso"));
    $("opt-liga").addEventListener("change", e => {
      opt.ligado = e.target.checked;
      selecionadoId = null;
      renderizar({ reenquadrar: true });
    });
    document.addEventListener("keydown", e => { if (e.key === "Escape") selecionar(null); });

    if (mobile.matches) $("sidebar").classList.add("collapsed");
    mobile.addEventListener("change", () => { $("sidebar").classList.toggle("collapsed",mobile.matches); if (estado) renderizar({reenquadrar:true}); });
    let resizeTimer;
    window.addEventListener("resize", () => { clearTimeout(resizeTimer); resizeTimer=setTimeout(()=>{if(estado && mobile.matches) renderizar({});},120); });
    (async function iniciar() {
      if (!(await chamar("/api/estado"))) return;
      ctl.sem = estado.respSemestreRef || 1;
      ctl.horas = estado.respLimiteHoras || 420;
      await recalcular();
    })();