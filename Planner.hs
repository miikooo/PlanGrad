module Planner where

import Types
import Graphs (ordenacaoTopologica, ancestraisDeVarios)
import Eligibility
import Data.List (sortOn, elemIndex)
import Data.Maybe (fromMaybe)
import Data.Ord (Down(..))
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Map as Map
import qualified Data.Text as T

-- | Retorna o subconjunto de disciplinas que levam direta ou indiretamente às etapas do TCC.
matrizCaminhoTCC :: PPC -> [Disciplina]
matrizCaminhoTCC ppc =
    let cadeia = ancestraisDeVarios (disciplinas ppc) (etapasTCC ppc)
    in filter (\d -> idDisciplina d `Set.member` cadeia) (disciplinas ppc)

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

-- | Prioriza reprovações e disciplinas da cadeia crítica até o TCC.
ordenarElegiveisTCC :: ConfiguracaoPlano -> PPC -> Trajetoria -> [Disciplina]
ordenarElegiveisTCC cfg ppc traj =
    let dominio    = case objetivoAlvo cfg of
            ChegarAoTCC   -> matrizCaminhoTCC ppc
            ConcluirCurso -> disciplinas ppc
        elegiveis  = disciplinasElegiveis cfg dominio traj
        cadeiaTCC  = Set.fromList (map idDisciplina (matrizCaminhoTCC ppc))
        ordemIdeal = ordenacaoTopologica dominio
        pos d      = fromMaybe 999 (elemIndex (idDisciplina d) ordemIdeal)
        grupo d    =
            let ehTCC = idDisciplina d `Set.member` cadeiaTCC
            in case statusAtual (idDisciplina d) traj of
                Reprovada -> if ehTCC then (0 :: Int) else 1
                _ | ehTCC                        -> 2
                  | semestre d <= semestreRef traj -> 3
                  | otherwise                    -> 4
        chave d    =
            ( grupo d
            , Down (profundidadeDependentes dominio (idDisciplina d))
            , Down (contarDependentes dominio (idDisciplina d))
            , semestre d
            , Down (cargaHoraria d)
            , pos d
            )
    in sortOn chave elegiveis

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
    in traj { semestreRef = semestreRef traj + 1, estadoDisciplinas = mapa1 }

-- | Verifica se alguma disciplina obrigatória do alvo excede o limite de carga configurado.
verificarCapacidadeMinima :: ConfiguracaoPlano -> PPC -> Either ErroValidacao ()
verificarCapacidadeMinima cfg ppc =
    let dominio = case objetivoAlvo cfg of
            ChegarAoTCC   -> matrizCaminhoTCC ppc
            ConcluirCurso -> disciplinas ppc
        excedentes = [ d | d <- dominio, cargaHoraria d > limiteCarga cfg ]
    in case excedentes of
        (d:_) -> Left (CargaInsuficienteParaDisciplina (idDisciplina d) (nome d) (cargaHoraria d) (limiteCarga cfg))
        []    -> Right ()

-- | Simula cronologicamente semestre a semestre até cumprir o objetivo configurado.
simularTrajetoria :: ConfiguracaoPlano -> PPC -> Trajetoria -> Either ErroValidacao [SemestrePlanejado]
simularTrajetoria cfg ppc trajInicial = do
    verificarCapacidadeMinima cfg ppc
    pure (loop (0 :: Int) trajInicial)
  where
    dominio = case objetivoAlvo cfg of
        ChegarAoTCC   -> matrizCaminhoTCC ppc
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
                            ++ [ T.pack "Semestre de espera: pré-requisitos pendentes ou semestre mínimo ainda não atingido." | null todasSem ]
                semPlan      = SemestrePlanejado
                    { spNumero       = semestreRef traj
                    , spDisciplinas  = todasSem
                    , spCargaTotal   = cargaTot
                    , spCargaEmCurso = cargaEmCurso
                    , spObservacoes  = obs
                    }
                trajFutura   = avancarUmSemestre novas emCursoAtual traj
            in semPlan : loop (passos + 1) trajFutura

-- | Calcula os 3 marcos principais: Desbloquear TCC, Concluir TCC e Concluir Curso.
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
        semConcCurso = case reverse semsCurso of
            (ult:_) -> Just (spNumero ult)
            []      -> Just (semestreRef traj)
    in (semDesbloq, semConcTCC, semConcCurso)