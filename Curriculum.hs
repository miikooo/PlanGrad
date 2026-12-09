--carrega e interpreta a matriz curricular.

{-# LANGUAGE OverloadedStrings #-}

module Curriculum where

import Types
import Data.Aeson (eitherDecodeStrict)
import qualified Data.ByteString as B
import Control.Exception (try, SomeException)
import qualified Data.Text as T


--recebe o json e transforma em haskell
carregarListaDisciplinas :: FilePath -> IO [Disciplina]
carregarListaDisciplinas caminho = do
    tentativa <- try (B.readFile caminho) :: IO (Either SomeException B.ByteString)
    case tentativa of
        Left _ -> return []
        Right conteudo -> case eitherDecodeStrict conteudo of
            Left erro -> do
                putStrLn $ "[Aviso] Falha ao decodificar " ++ caminho ++ ": " ++ erro
                return []
            Right discs -> return discs

carregarPrimeiroDisponivel :: [FilePath] -> IO [Disciplina]
carregarPrimeiroDisponivel [] = return []
carregarPrimeiroDisponivel (x:xs) = do
    res <- carregarListaDisciplinas x
    if not (null res) then return res else carregarPrimeiroDisponivel xs

ofertaRegularBCC :: Disciplina -> Disciplina
ofertaRegularBCC d = case ofertaCadastrada d of
    Just _ -> d
    Nothing -> d { ofertaCadastrada = Just (if odd (semestre d) then OfertaSemestresImpares else OfertaSemestresPares) }

carregarRepositorioPPCs :: IO [PPC]
carregarRepositorioPPCs = do
    discsBCC <- carregarPrimeiroDisponivel ["bcc_blumenau.json", "bcc_blumenau_3.json"]
    if null discsBCC
        then return []
        else return
            [ PPC
                { idPPC          = PPCID "IFC-BLU-BCC-2023"
                , instituicao    = "Instituto Federal Catarinense (IFC) — Campus Blumenau"
                , curso          = "Bacharelado em Ciência da Computação"
                , versaoPPC      = "PPC 2023 (Matriz Vigente)"
                , vigenciaPPC    = "2023/1 — Atual"
                , origemDados    = "Matriz Curricular Oficial cadastrada no repositório PlanGrad"
                , observacoesPPC = Just "TCC dividido em 2 etapas obrigatórias: Projeto de TCC (CCB0946) e TCC (CCB0949). Oferta regular estimada pela paridade da matriz; turmas reais dependem do calendário acadêmico."
                , unidadeCarga   = HorasAula
                , etapasTCC      = [DisciplinaID "CCB0946", DisciplinaID "CCB0949"]
                , disciplinas    = map ofertaRegularBCC discsBCC
                }
            ]