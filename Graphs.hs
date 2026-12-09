--implementa as operações sobre grafos
--DAG

module Graphs
    ( Grafo
    , construirGrafo
    , encontrarPreRequisitosFantasmas
    , encontrarPreRequisitosDuplicados
    , temCiclo
    , validarPPC
    , ordenacaoTopologica
    , ancestraisDe
    , ancestraisDeVarios
    , dependentesTransitivosDe
    ) where

import Types
import Data.List (nub)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

--sinonimo
type Grafo = Map DisciplinaID [DisciplinaID]

construirGrafo :: [Disciplina] -> Grafo
construirGrafo matriz =
    Map.fromList [ (idDisciplina d, nub (extrairIdsRegra (regraPreReq d))) | d <- matriz ]

encontrarPreRequisitosFantasmas :: Grafo -> [DisciplinaID]
encontrarPreRequisitosFantasmas grafo =
    let idsValidos = Map.keysSet grafo
        todosReqs  = concat (Map.elems grafo)
    in Set.toList (Set.fromList [ req | req <- todosReqs, not (req `Set.member` idsValidos) ])

encontrarPreRequisitosDuplicados :: [Disciplina] -> [(DisciplinaID, [DisciplinaID])]
encontrarPreRequisitosDuplicados matriz =
    [ (idDisciplina d, dups)
    | d <- matriz
    , let brutos = extrairIdsRegra (regraPreReq d)
    , let dups   = nub [ x | (i, x) <- zip [0 :: Int ..] brutos, x `elem` take i brutos ]
    , not (null dups)
    ]

temCiclo :: [Disciplina] -> Bool
temCiclo matriz =
    let grafo = construirGrafo matriz
        explorar (True, vis) _ = (True, vis)
        explorar (False, vis) no = dfs Set.empty vis no
--se ja está no caminho atual da busca, descobre um cilco
        dfs emCurso visitados u
            | u `Set.member` emCurso   = (True, visitados)
            | u `Set.member` visitados = (False, visitados)
            | otherwise =
                let emCurso' = Set.insert u emCurso
                    vizinhos = Map.findWithDefault [] u grafo
                    (achou, visitados') = foldl (passo emCurso') (False, visitados) vizinhos
                in (achou, Set.insert u visitados')

        passo _ (True, vis) _ = (True, vis)
        passo emCurso' (False, vis) v = dfs emCurso' vis v
    in fst (foldl explorar (False, Set.empty) (Map.keys grafo))

--valida o PPC antes de planejar
validarPPC :: PPC -> Either ErroValidacao ()
validarPPC ppc
    | null (disciplinas ppc) = Left CurriculoVazio
    | not (null fantasmas)   = Left (PreRequisitosFantasmas fantasmas)
    | not (null duplicados)  = Left (PreRequisitosDuplicados duplicados)
    | temCiclo (disciplinas ppc) = Left CicloDetectado
    | not (null tccInvalidos) = Left (EtapasTCCInvalidas tccInvalidos)
    | otherwise              = Right ()
  where
    grafo        = construirGrafo (disciplinas ppc)
    idsValidos   = Map.keysSet grafo
    fantasmas    = encontrarPreRequisitosFantasmas grafo
    duplicados   = encontrarPreRequisitosDuplicados (disciplinas ppc)
    tccInvalidos = [ tid | tid <- etapasTCC ppc, not (tid `Set.member` idsValidos) ]

--organização de vértices de um grafo respeitando as dependencias
ordenacaoTopologica :: [Disciplina] -> [DisciplinaID]
ordenacaoTopologica matriz =
    let adj = construirGrafo matriz
        visitar (vis, acc) u
            | u `Set.member` vis = (vis, acc)
            | otherwise =
                let reqs = Map.findWithDefault [] u adj
                    (vis', acc') = foldl visitar (Set.insert u vis, acc) reqs
                in (vis', acc' ++ [u])
    in snd (foldl visitar (Set.empty, []) (map idDisciplina matriz))

--encontra os pre requisitos de um disciplina diretos ou indiretos
ancestraisDe :: [Disciplina] -> DisciplinaID -> Set DisciplinaID
ancestraisDe matriz alvo = ancestraisDeVarios matriz [alvo]

ancestraisDeVarios :: [Disciplina] -> [DisciplinaID] -> Set DisciplinaID
ancestraisDeVarios matriz alvos =
    let mapa = construirGrafo matriz
        buscar acc [] = acc
        buscar acc (x:xs)
            | x `Set.member` acc = buscar acc xs
            | otherwise =
                let reqs = Map.findWithDefault [] x mapa
                in buscar (Set.insert x acc) (reqs ++ xs)
    in buscar Set.empty alvos

-- retorna todas as disciplinas que dependem direta ou indiretamente de uma disciplina base.
dependentesTransitivosDe :: [Disciplina] -> DisciplinaID -> Set DisciplinaID
dependentesTransitivosDe matriz baseId =
    let diretos u = [ idDisciplina d | d <- matriz, u `elem` extrairIdsRegra (regraPreReq d) ]
        buscar acc [] = acc
        buscar acc (x:xs)
            | x `Set.member` acc = buscar acc xs
            | otherwise =
                let filhos = diretos x
                in buscar (Set.insert x acc) (filhos ++ xs)
    in Set.delete baseId (buscar Set.empty [baseId])