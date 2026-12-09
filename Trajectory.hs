--gerencia a situação acadêmica do estudante.

module Trajectory where

import Types
import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as T

normalizarID :: String -> DisciplinaID
normalizarID codigo = DisciplinaID (T.toUpper (T.strip (T.pack codigo)))

disciplinaExiste :: DisciplinaID -> [Disciplina] -> Bool
disciplinaExiste idBusca = any (\d -> idDisciplina d == idBusca)
estaCumprida :: EstadoDisciplina -> Bool
estaCumprida ConcluidaConfirmada   = True
estaCumprida ConcluidaPorSuposicao = True
estaCumprida Dispensada            = True
estaCumprida _                     = False
avaliarRegraMapa :: Map DisciplinaID EstadoDisciplina -> RegraPreRequisito -> Bool
avaliarRegraMapa mapa regra = case regra of
    SemPreRequisito -> True
    Obrigatorio cid -> maybe False estaCumprida (Map.lookup cid mapa)
    TodosDe rs      -> all (avaliarRegraMapa mapa) rs
    QualquerUmDe rs -> any (avaliarRegraMapa mapa) rs

requisitosQuebrados :: Trajetoria -> DisciplinaID -> [DisciplinaID]
requisitosQuebrados traj cid = Map.findWithDefault [] cid (quebrasRequisitos traj)

regraComQuebras :: [DisciplinaID] -> RegraPreRequisito -> RegraPreRequisito
regraComQuebras ids regra = case regra of
    Obrigatorio cid | cid `elem` ids -> SemPreRequisito
    TodosDe rs -> TodosDe (map (regraComQuebras ids) rs)
    QualquerUmDe rs -> QualquerUmDe (map (regraComQuebras ids) rs)
    _ -> regra

regraEfetiva :: Trajetoria -> Disciplina -> RegraPreRequisito
regraEfetiva traj d = regraComQuebras (requisitosQuebrados traj (idDisciplina d)) (regraPreReq d)

alterarQuebra :: [Disciplina] -> DisciplinaID -> DisciplinaID -> Bool -> Trajetoria -> Either String (Trajetoria, [DisciplinaID])
alterarQuebra matriz alvo req ativa traj = case [d | d <- matriz, idDisciplina d == alvo] of
    [d] | req `elem` extrairIdsRegra (regraPreReq d) ->
        let atuais = requisitosQuebrados traj alvo
            novos = if ativa then req : filter (/= req) atuais else filter (/= req) atuais
            qs = if null novos then Map.delete alvo (quebrasRequisitos traj) else Map.insert alvo novos (quebrasRequisitos traj)
            t = traj { quebrasRequisitos = qs }
            (m, invalidas) = invalidarSuposicoesComQuebras matriz qs (estadoDisciplinas t)
        in Right (t { estadoDisciplinas = m }, invalidas)
    _ -> Left "Pré-requisito não pertence à disciplina."

--a situação individual do estudante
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
        , quebrasRequisitos = Map.empty
        , adiadasNoAtual    = Set.empty
        }
invalidarSuposicoesDependentes
    :: [Disciplina]
    -> Map DisciplinaID EstadoDisciplina
    -> (Map DisciplinaID EstadoDisciplina, [DisciplinaID])
invalidarSuposicoesDependentes matriz = invalidarSuposicoesComQuebras matriz Map.empty

--caso reprove os outros pré requisitos tbm se atrasam
invalidarSuposicoesComQuebras
    :: [Disciplina]
    -> Map DisciplinaID [DisciplinaID]
    -> Map DisciplinaID EstadoDisciplina
    -> (Map DisciplinaID EstadoDisciplina, [DisciplinaID])
invalidarSuposicoesComQuebras matriz qs = passo []
  where
    passo acumuladas mapa =
        let quebradas =
                [ idDisciplina d
                | d <- matriz
                , Map.lookup (idDisciplina d) mapa == Just ConcluidaPorSuposicao
                , not (avaliarRegraMapa mapa (regraComQuebras (Map.findWithDefault [] (idDisciplina d) qs) (regraPreReq d)))
                ]
        in if null quebradas
           then (mapa, acumuladas)
           else
               let mapa' = foldl (\acc cid -> Map.insert cid Pendente acc) mapa quebradas
               in passo (acumuladas ++ quebradas) mapa'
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
                else invalidarSuposicoesComQuebras matriz (quebrasRequisitos traj) mapaInserido
            adiadas = if novoEstado `elem` [Pendente, Reprovada]
                       then Set.insert idDisc (adiadasNoAtual traj)
                       else Set.delete idDisc (adiadasNoAtual traj)
        in Right (traj { estadoDisciplinas = mapaFinal, adiadasNoAtual = adiadas }, quebradas)