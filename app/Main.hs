{-# LANGUAGE OverloadedStrings #-}

module Main where

import Types
import Curriculum (carregarRepositorioPPCs)
import Graphs (validarPPC)
import Trajectory (inicializarProgressaoIdeal)
import WebServer (iniciarServidor)

main :: IO ()
main = do
    putStrLn "\n============================================="
    putStrLn "   PLANGRAD — Planejador de Trajetória ao TCC"
    putStrLn "============================================="

    ppcs <- carregarRepositorioPPCs
    case ppcs of
        [] -> putStrLn "[ERRO] Nenhum PPC encontrado (verifique bcc_blumenau.json na pasta do projeto)."
        (ppcPrincipal:_) ->
            case validarPPC ppcPrincipal of
                Left erro -> putStrLn $ "[ERRO DE VALIDAÇÃO DO PPC] " ++ show erro
                Right ()  -> do
                    putStrLn "[Sistema] PPC validado com sucesso (sem ciclos ou pré-requisitos inválidos)."
                    let trajInicial = inicializarProgressaoIdeal ppcPrincipal 1
                    iniciarServidor ppcs trajInicial