module Trajectory where

import Types
import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Text as T

normalizarID :: String -> DisciplinaID
normalizarID codigo = DisciplinaID (T.toUpper (T.strip (T.pack codigo)))

disciplinaExiste :: DisciplinaID -> [Disciplina] -> Bool
disciplinaExiste idBusca = any (\d -> idDisciplina d == idBusca)

-- | Predicado que unifica cumprimento confirmado, presumido ou dispensado.
estaCumprida :: EstadoDisciplina -> Bool
estaCumprida ConcluidaConfirmada   = True
estaCumprida ConcluidaPorSuposicao = True
estaCumprida Dispensada            = True
estaCumprida _                     = False

-- | Avalia recursivamente uma regra de pré-requisito contra um mapa de estados.
avaliarRegraMapa :: Map DisciplinaID EstadoDisciplina -> RegraPreRequisito -> Bool
avaliarRegraMapa mapa regra = case regra of
    SemPreRequisito -> True
    Obrigatorio cid -> maybe False estaCumprida (Map.lookup cid mapa)
    TodosDe rs      -> all (avaliarRegraMapa mapa) rs
    QualquerUmDe rs -> any (avaliarRegraMapa mapa) rs

-- | Inicializa a trajetória pela regra de progressão ideal a partir do semestre de referência.
inicializarProgressaoIdeal :: PPC -> Int -> Trajetoria
inicializarProgressaoIdeal ppc semInformado =
    let semRef = max 1 semInformado
        estadosIniciais = Map.fromList
            [ ( idDisciplina d
              , if semestre d < semRef then ConcluidaPorSuposicao else Pendente
              )
            | d <- disciplinas ppc
            ]
    in Trajetoria
        { ppcBase           = idPPC ppc
        , semestreRef       = semRef
        , estadoDisciplinas = estadosIniciais
        }

-- | Se uma disciplina estava apenas como ConcluidaPorSuposicao e perdeu algum pré-requisito,
-- volta para Pendente em cascata e retorna a lista das disciplinas afetadas.
invalidarSuposicoesDependentes
    :: [Disciplina]
    -> Map DisciplinaID EstadoDisciplina
    -> (Map DisciplinaID EstadoDisciplina, [DisciplinaID])
invalidarSuposicoesDependentes matriz = passo []
  where
    passo acumuladas mapa =
        let quebradas =
                [ idDisciplina d
                | d <- matriz
                , Map.lookup (idDisciplina d) mapa == Just ConcluidaPorSuposicao
                , not (avaliarRegraMapa mapa (regraPreReq d))
                ]
        in if null quebradas
           then (mapa, acumuladas)
           else
               let mapa' = foldl (\acc cid -> Map.insert cid Pendente acc) mapa quebradas
               in passo (acumuladas ++ quebradas) mapa'

-- | Atualiza o estado de qualquer disciplina (de qualquer semestre) e propaga efeitos.
atualizarSituacao
    :: [Disciplina]
    -> DisciplinaID
    -> EstadoDisciplina
    -> Trajetoria
    -> Either String (Trajetoria, [DisciplinaID])
atualizarSituacao matriz idDisc novoEstado traj
    | not (disciplinaExiste idDisc matriz) =
        Left "Código de disciplina não encontrado na matriz curricular."
    | otherwise =
        let mapaInserido = Map.insert idDisc novoEstado (estadoDisciplinas traj)
            (mapaFinal, quebradas) =
                if estaCumprida novoEstado
                then (mapaInserido, [])
                else invalidarSuposicoesDependentes matriz mapaInserido
        in Right (traj { estadoDisciplinas = mapaFinal }, quebradas)