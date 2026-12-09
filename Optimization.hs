--implementa critérios alternativos de planejamento
--parei de chamar

module Optimization where

import Types
import Graphs (ordenacaoTopologica)
import Eligibility (disciplinasElegiveis, statusAtual)
import Planner
import Data.List (sortOn, elemIndex, nubBy)
import Data.Maybe (fromMaybe)
import Data.Ord (Down(..))
import Data.Text (Text)
import qualified Data.Text as T

--compara as tres estratégias
data CriterioPlanejamento
    = TrajetoMaisRapidoTCC
    | CargaEquilibradaTCC
    | OrdemTopologicaCurricular
    deriving (Show, Eq)

data PlanoAlternativo = PlanoAlternativo
    { altCriterio         :: CriterioPlanejamento
    , altNome             :: Text
    , altDescricao        :: Text
    , altSemestres        :: [SemestrePlanejado]
    , altSemestreTCC      :: Maybe Int
    , altDisciplinasBase  :: [Disciplina]
    , altHorasBase        :: Int
    , altDesbloqueios     :: Int
    , altPontuacao        :: Double
    } deriving (Show, Eq)

nomeCriterio :: CriterioPlanejamento -> (Text, Text)
nomeCriterio crit = case crit of
    TrajetoMaisRapidoTCC ->
        ( T.pack "Trajeto Mais Rápido até o TCC"
        , T.pack "Prioriza exclusivamente as cadeias críticas que desbloqueiam as etapas do TCC."
        )
    CargaEquilibradaTCC ->
        ( T.pack "Carga Horária Equilibrada"
        , T.pack "Distribui a carga horária média entre os semestres até o TCC para evitar picos."
        )
    OrdemTopologicaCurricular ->
        ( T.pack "Ordem Curricular Sugerida"
        , T.pack "Segue a sequência semestral padrão da matriz respeitando pré-requisitos."
        )

simularComCriterio :: CriterioPlanejamento -> ConfiguracaoPlano -> PPC -> Trajetoria -> [SemestrePlanejado]
simularComCriterio crit cfg ppc trajInicial =
    let subMatriz = matrizCaminhoTCC ppc
        horasRestantes = sum
            [ cargaHoraria d
            | d <- subMatriz
            , statusAtual (idDisciplina d) trajInicial `notElem` [ConcluidaConfirmada, ConcluidaPorSuposicao, Dispensada]
            ]
        semsRapidos = either (const []) id (simularTrajetoria (cfg { objetivoAlvo = ChegarAoTCC }) ppc trajInicial)
        qtdSems     = max 1 (length semsRapidos)
        tetoSuave   = max 180 (min (limiteCarga cfg) (((horasRestantes `div` qtdSems) + 59) `div` 60 * 60 + 60))
    in case crit of
        TrajetoMaisRapidoTCC -> semsRapidos
        CargaEquilibradaTCC  ->
            either (const []) id (simularTrajetoria (cfg { objetivoAlvo = ChegarAoTCC, limiteCarga = tetoSuave }) ppc trajInicial)
        OrdemTopologicaCurricular ->
            simularTopologico (0 :: Int) trajInicial
  where
    subMatriz = matrizCaminhoTCC ppc
    ordem     = ordenacaoTopologica subMatriz
    pos d     = fromMaybe 999 (elemIndex (idDisciplina d) ordem)

    simularTopologico passos traj
        | passos >= 24 = []
        | all (\d -> statusAtual (idDisciplina d) traj `elem` [ConcluidaConfirmada, ConcluidaPorSuposicao, Dispensada]) subMatriz = []
        | otherwise =
            let eleg = sortOn (\d -> (semestre d, pos d)) (disciplinasElegiveis cfg subMatriz traj)
                esc  = selecionarPorCarga (limiteCarga cfg) eleg
                sp   = SemestrePlanejado (semestreRef traj) esc (sum (map cargaHoraria esc)) 0 []
            in if null esc
               then sp : simularTopologico (passos + 1) (traj { semestreRef = semestreRef traj + 1 })
               else sp : simularTopologico (passos + 1) (avancarUmSemestre esc [] traj)

compararAlternativas :: ConfiguracaoPlano -> PPC -> Trajetoria -> [PlanoAlternativo]
compararAlternativas cfg ppc traj =
    let criterios = [TrajetoMaisRapidoTCC, CargaEquilibradaTCC, OrdemTopologicaCurricular]
        subMatriz = matrizCaminhoTCC ppc
        ultimaEtapa = case reverse (etapasTCC ppc) of
            (x:_) -> Just x
            []    -> Nothing

        avaliar c =
            let (titulo, desc) = nomeCriterio c
                sems = simularComCriterio c cfg ppc traj
                base = case sems of
                    (s0:_) -> spDisciplinas s0
                    []     -> []
                horasB = sum (map cargaHoraria base)
                desblq = sum (map (contarDependentes subMatriz . idDisciplina) base)
                semTCC = do
                    uid <- ultimaEtapa
                    case [ spNumero sp | sp <- sems, any (\d -> idDisciplina d == uid) (spDisciplinas sp) ] of
                        (s:_) -> Just s
                        []    -> Nothing
                penalidadeSems = fromIntegral (length sems) * 15.0
                pontos = max 0.0 (120.0 - penalidadeSems + fromIntegral desblq * 4.0)
            in PlanoAlternativo c titulo desc sems semTCC base horasB desblq pontos

        todos  = map avaliar criterios
        assinatura a = map (map idDisciplina . spDisciplinas) (altSemestres a)
        unicos = nubBy (\a b -> assinatura a == assinatura b) todos
    in sortOn (Down . altPontuacao) unicos