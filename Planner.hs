--simula e planeja os semestres.

module Planner where

import Types
import Graphs (ordenacaoTopologica, ancestraisDeVarios)
import Eligibility
import Trajectory (regraEfetiva, regraComQuebras)
import Data.List (sortOn, elemIndex)
import Data.Maybe (fromMaybe)
import Data.Ord (Down(..))
import qualified Data.Set as Set
import qualified Data.Map as Map
import qualified Data.Text as T

matrizCaminhoTCC :: PPC -> [Disciplina]
matrizCaminhoTCC ppc =
    let cadeia = ancestraisDeVarios (disciplinas ppc) (etapasTCC ppc)
    in filter (\d -> idDisciplina d `Set.member` cadeia) (disciplinas ppc)

matrizCaminhoTCCPara :: PPC -> Trajetoria -> [Disciplina]
matrizCaminhoTCCPara ppc traj =
    let matriz = disciplinas ppc
        efetiva d =
            let r = regraEfetiva traj d
                historica = foiCumprida (idDisciplina d) traj || statusAtual (idDisciplina d) traj == EmAndamento
                faltantes = filter (\cid -> not (foiCumprida cid traj)) (extrairIdsRegra r)
            in d { regraPreReq = if historica then regraComQuebras faltantes r else r }
        cadeia = ancestraisDeVarios (map efetiva matriz) (etapasTCC ppc)
    in filter (\d -> idDisciplina d `Set.member` cadeia) matriz

profundidadeDependentes :: [Disciplina] -> DisciplinaID -> Int
profundidadeDependentes matriz idBase =
    let filhos = [ idDisciplina d | d <- matriz, idBase `elem` extrairIdsRegra (regraPreReq d) ]
    in case filhos of
        [] -> 0
        xs -> 1 + maximum (map (profundidadeDependentes matriz) xs)

contarDependentes :: [Disciplina] -> DisciplinaID -> Int
contarDependentes matriz idInicial =
    Set.size (buscar Set.empty (filhosDiretos idInicial))
  where
    filhosDiretos u = [ idDisciplina d | d <- matriz, u `elem` extrairIdsRegra (regraPreReq d) ]
    buscar acc [] = acc
    buscar acc (x:xs)
        | x `Set.member` acc = buscar acc xs
        | otherwise          = buscar (Set.insert x acc) (filhosDiretos x ++ xs)

--organiza por emestre original, a profundidade das dependências, a quantidade de dependentes, a carga horária e a posição na ordenação topológica  
--heuristica lazy evaluation
ordenarElegiveisTCC :: ConfiguracaoPlano -> PPC -> Trajetoria -> [Disciplina]
ordenarElegiveisTCC cfg ppc traj =
    let dominio    = case objetivoAlvo cfg of
            ChegarAoTCC   -> matrizCaminhoTCCPara ppc traj
            ConcluirCurso -> disciplinas ppc
        etapas = etapasTCC ppc
        etapasAnteriores d = takeWhile (/= idDisciplina d) etapas
        etapaLiberada d = not (considerarOferta cfg) || idDisciplina d `notElem` etapas
                       || all (`foiCumprida` traj) (etapasAnteriores d)
        elegiveis  = filter (\d -> idDisciplina d `Set.notMember` adiadasNoAtual traj && etapaLiberada d)
                       (disciplinasElegiveis cfg dominio traj)
        cadeiaTCC  = Set.fromList (map idDisciplina (matrizCaminhoTCCPara ppc traj))
        ordemIdeal = ordenacaoTopologica dominio
        pos d      = fromMaybe 999 (elemIndex (idDisciplina d) ordemIdeal)
        grupo d    =
            let ehTCC = idDisciplina d `Set.member` cadeiaTCC
            in if considerarOferta cfg && length etapas > 1 && idDisciplina d == last etapas
               then (-1 :: Int)
               else case statusAtual (idDisciplina d) traj of
                    Reprovada -> if ehTCC then (0 :: Int) else 2
                    _ | ehTCC -> 1
                      | otherwise -> 3
        chave d    =
            ( grupo d
            , semestre d
            , Down (profundidadeDependentes dominio (idDisciplina d))
            , Down (contarDependentes dominio (idDisciplina d))
            , Down (cargaHoraria d)
            , pos d
            )
    in sortOn chave elegiveis

--algoritmo guloso: um problema
selecionarPorCarga :: Int -> [Disciplina] -> [Disciplina]
selecionarPorCarga _ [] = []
selecionarPorCarga limite (d:ds)
    | cargaHoraria d <= limite = d : selecionarPorCarga (limite - cargaHoraria d) ds
    | otherwise                = selecionarPorCarga limite ds

gerarPlanoSemestre :: ConfiguracaoPlano -> PPC -> Trajetoria -> [Disciplina]
gerarPlanoSemestre cfg ppc traj =
    let emCurso = [ d | d <- disciplinas ppc, statusAtual (idDisciplina d) traj == EmAndamento ]
        cargaOcupada = sum (map cargaHoraria emCurso)
        saldo = max 0 (limiteCarga cfg - cargaOcupada)
    in selecionarPorCarga saldo (ordenarElegiveisTCC cfg ppc traj)

avancarUmSemestre :: [Disciplina] -> [Disciplina] -> Trajetoria -> Trajetoria
avancarUmSemestre concluidasNoSem emCursoNoSem traj =
    let mapa0 = estadoDisciplinas traj
        mapa1 = foldl (\acc d -> Map.insert (idDisciplina d) ConcluidaConfirmada acc) mapa0 (concluidasNoSem ++ emCursoNoSem)
    in traj { semestreRef = semestreRef traj + 1, estadoDisciplinas = mapa1, adiadasNoAtual = Set.empty }
verificarCapacidadeMinima :: ConfiguracaoPlano -> PPC -> Trajetoria -> Either ErroValidacao ()
verificarCapacidadeMinima cfg ppc traj =
    let dominio = case objetivoAlvo cfg of
            ChegarAoTCC   -> matrizCaminhoTCCPara ppc traj
            ConcluirCurso -> disciplinas ppc
        excedentes = [ d | d <- dominio, not (foiCumprida (idDisciplina d) traj), statusAtual (idDisciplina d) traj /= EmAndamento, cargaHoraria d > limiteCarga cfg ]
    in case excedentes of
        (d:_) -> Left (CargaInsuficienteParaDisciplina (idDisciplina d) (nome d) (cargaHoraria d) (limiteCarga cfg))
        []    -> Right ()
simularTrajetoria :: ConfiguracaoPlano -> PPC -> Trajetoria -> Either ErroValidacao [SemestrePlanejado]
simularTrajetoria cfg ppc trajInicial = do
    verificarCapacidadeMinima cfg ppc trajInicial
    pure (loop (0 :: Int) trajInicial)
  where
    dominio = case objetivoAlvo cfg of
        ChegarAoTCC   -> matrizCaminhoTCCPara ppc trajInicial
        ConcluirCurso -> disciplinas ppc

    objetivoAtingido traj =
        all (\d -> foiCumprida (idDisciplina d) traj) dominio

    loop passos traj
        | passos >= 24          = []
        | objetivoAtingido traj = []
        | otherwise =
            let emCursoAtual = if passos == 0
                               then [ d | d <- disciplinas ppc, statusAtual (idDisciplina d) traj == EmAndamento ]
                               else []
                cargaEmCurso = sum (map cargaHoraria emCursoAtual)
                saldo        = max 0 (limiteCarga cfg - cargaEmCurso)
                novas        = selecionarPorCarga saldo (ordenarElegiveisTCC cfg ppc traj)
                todasSem     = emCursoAtual ++ novas
                cargaTot     = sum (map cargaHoraria todasSem)
                obs          = [ T.pack ("Inclui " ++ show (length emCursoAtual) ++ " disciplina(s) em andamento.") | not (null emCursoAtual) ]
                            ++ [ T.pack "Semestre de espera: oferta, pré-requisitos ou semestre mínimo." | null todasSem ]
                semPlan      = SemestrePlanejado
                    { spNumero       = semestreRef traj
                    , spDisciplinas  = todasSem
                    , spCargaTotal   = cargaTot
                    , spCargaEmCurso = cargaEmCurso
                    , spObservacoes  = obs
                    }
                trajFutura   = avancarUmSemestre novas emCursoAtual traj
            in semPlan : loop (passos + 1) trajFutura

calcularMarcosTCC :: ConfiguracaoPlano -> PPC -> Trajetoria -> (Maybe Int, Maybe Int, Maybe Int)
calcularMarcosTCC cfg ppc traj =
    let cfgTCC      = cfg { objetivoAlvo = ChegarAoTCC }
        cfgCurso    = cfg { objetivoAlvo = ConcluirCurso }
        semsTCC     = either (const []) id (simularTrajetoria cfgTCC ppc traj)
        semsCurso   = either (const []) id (simularTrajetoria cfgCurso ppc traj)
        primeiraId  = case etapasTCC ppc of
            (x:_) -> Just x
            []    -> Nothing
        ultimaId    = case reverse (etapasTCC ppc) of
            (x:_) -> Just x
            []    -> Nothing
        semDesbloq  = do
            pid <- primeiraId
            let encontrou = [ spNumero sp | sp <- semsTCC, any (\d -> idDisciplina d == pid) (spDisciplinas sp) ]
            case encontrou of
                (s:_) -> Just s
                []    -> if foiCumprida pid traj then Just (semestreRef traj) else Nothing
        semConcTCC  = do
            uid <- ultimaId
            let encontrou = [ spNumero sp | sp <- semsTCC, any (\d -> idDisciplina d == uid) (spDisciplinas sp) ]
            case encontrou of
                (s:_) -> Just s
                []    -> if foiCumprida uid traj then Just (semestreRef traj) else Nothing
        concluidasCurso = Set.fromList [idDisciplina d | sp <- semsCurso, d <- spDisciplinas sp]
        cursoCompleto = all (\d -> foiCumprida (idDisciplina d) traj || idDisciplina d `Set.member` concluidasCurso) (disciplinas ppc)
        semConcCurso = if not cursoCompleto then Nothing else case reverse semsCurso of
            (ult:_) -> Just (spNumero ult)
            []      -> Just (semestreRef traj)
    in (semDesbloq, semConcTCC, semConcCurso)