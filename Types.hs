--define os tipos de dados do sistema

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}

module Types where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Map (Map)
import Data.Set (Set)
import Data.Foldable (toList)
import GHC.Generics (Generic)
import Data.Aeson
import Data.Aeson.Types (Parser)
newtype InstituicaoID = InstituicaoID Text
    deriving stock (Show, Eq, Ord, Generic)
    deriving anyclass (FromJSON, ToJSON, FromJSONKey, ToJSONKey)

newtype CursoID = CursoID Text
    deriving stock (Show, Eq, Ord, Generic)
    deriving anyclass (FromJSON, ToJSON, FromJSONKey, ToJSONKey)

newtype PPCID = PPCID Text
    deriving stock (Show, Eq, Ord, Generic)
    deriving anyclass (FromJSON, ToJSON, FromJSONKey, ToJSONKey)

newtype DisciplinaID = DisciplinaID Text
    deriving stock (Show, Eq, Ord, Generic)
    deriving anyclass (FromJSON, ToJSON, FromJSONKey, ToJSONKey)

--criação das infos próprias    
data UnidadeCarga
    = HorasAula
    | Creditos
    deriving (Show, Eq, Generic, ToJSON, FromJSON)
data OfertaSemestral
    = OfertaTodoSemestre
    | OfertaSemestresImpares
    | OfertaSemestresPares
    | OfertaEspecifica [Int]
    deriving (Show, Eq, Generic, ToJSON)

instance FromJSON OfertaSemestral where
    parseJSON = withText "OfertaSemestral" $ \t -> case T.toLower (T.strip t) of
        "todo_semestre" -> pure OfertaTodoSemestre
        "impares"       -> pure OfertaSemestresImpares
        "pares"         -> pure OfertaSemestresPares
        other           -> fail $ "Regra de oferta desconhecida: " ++ T.unpack other
data RegraPreRequisito
    = SemPreRequisito
    | Obrigatorio DisciplinaID
    | TodosDe [RegraPreRequisito]
    | QualquerUmDe [RegraPreRequisito]
    deriving (Show, Eq, Generic, ToJSON)
instance FromJSON RegraPreRequisito where
    parseJSON v@(Array arr) = do
        ids <- mapM parseJSON (toList arr) :: Parser [DisciplinaID]
        pure $ case ids of
            []  -> SemPreRequisito
            [x] -> Obrigatorio x
            xs  -> TodosDe (map Obrigatorio xs)
    parseJSON (Object o) = do
        tipo <- o .: "tipo" :: Parser Text
        case T.toLower tipo of
            "semprerequisito" -> pure SemPreRequisito
            "obrigatorio"     -> Obrigatorio <$> o .: "disciplina"
            "todosde"         -> TodosDe <$> o .: "regras"
            "qualquerumde"    -> QualquerUmDe <$> o .: "regras"
            _                 -> fail $ "Tipo de regra inválido: " ++ T.unpack tipo
    parseJSON _ = fail "Formato inválido para RegraPreRequisito"
extrairIdsRegra :: RegraPreRequisito -> [DisciplinaID]
extrairIdsRegra regra = case regra of
    SemPreRequisito  -> []
    Obrigatorio cid  -> [cid]
    TodosDe rs       -> concatMap extrairIdsRegra rs
    QualquerUmDe rs  -> concatMap extrairIdsRegra rs
data Disciplina = Disciplina
    { idDisciplina     :: DisciplinaID
    , nome             :: Text
    , semestre         :: Int
    , cargaHoraria     :: Int
    , regraPreReq      :: RegraPreRequisito
    , ofertaCadastrada :: Maybe OfertaSemestral
    , semestreMinimo   :: Maybe Int
    } deriving (Show, Eq, Generic, ToJSON)

instance FromJSON Disciplina where
    parseJSON = withObject "Disciplina" $ \o -> do
        cid    <- o .: "idDisciplina"
        nm     <- o .: "nome"
        sem    <- o .: "semestre"
        ch     <- o .: "cargaHoraria"
        regra  <- o .:? "preRequisitos" .!= SemPreRequisito
        oferta <- o .:? "oferta"
        semMin <- o .:? "semestreMinimo"
        pure $ Disciplina cid nm sem ch regra oferta semMin
data PPC = PPC
    { idPPC          :: PPCID
    , instituicao    :: Text
    , curso          :: Text
    , versaoPPC      :: Text
    , vigenciaPPC    :: Text
    , origemDados    :: Text
    , observacoesPPC :: Maybe Text
    , unidadeCarga   :: UnidadeCarga
    , etapasTCC      :: [DisciplinaID]
    , disciplinas    :: [Disciplina]
    } deriving (Show, Eq, Generic, ToJSON, FromJSON)

--as disciplinas recebem uma dessas informações
data EstadoDisciplina
    = ConcluidaConfirmada
    | ConcluidaPorSuposicao
    | EmAndamento
    | Pendente
    | Reprovada
    | NaoInformada
    | Dispensada
    deriving (Show, Eq, Ord, Generic, ToJSON, FromJSON)
data Trajetoria = Trajetoria
    { ppcBase           :: PPCID
    , semestreRef       :: Int
    , estadoDisciplinas :: Map DisciplinaID EstadoDisciplina
    , quebrasRequisitos :: Map DisciplinaID [DisciplinaID]
    , adiadasNoAtual    :: Set DisciplinaID
    } deriving (Show, Eq, Generic, ToJSON, FromJSON)

data ObjetivoPlanejamento
    = ChegarAoTCC
    | ConcluirCurso
    deriving (Show, Eq, Generic, ToJSON, FromJSON)

data ConfiguracaoPlano = ConfiguracaoPlano
    { limiteCarga      :: Int
    , considerarOferta :: Bool
    , objetivoAlvo     :: ObjetivoPlanejamento
    } deriving (Show, Eq, Generic, ToJSON, FromJSON)

data SemestrePlanejado = SemestrePlanejado
    { spNumero         :: Int
    , spDisciplinas    :: [Disciplina]
    , spCargaTotal     :: Int
    , spCargaEmCurso   :: Int
    , spObservacoes    :: [Text]
    } deriving (Show, Eq, Generic, ToJSON)

data MotivoBloqueio
    = ReqPendente DisciplinaID Text
    | ReqEmAndamento DisciplinaID Text
    | ReqReprovado DisciplinaID Text
    | ReqNaoInformado DisciplinaID Text
    | ReqAlternativoFaltante [Text]
    | NaoOfertadaNoSemestre Int Int
    | SemestreMinimoNaoAtingido Int Int
    deriving (Show, Eq, Generic, ToJSON)

data StatusPlanejamento
    = JaCumpridaConfirmada
    | JaCumpridaSuposicao
    | JaDispensada
    | CursandoAtualmente
    | SugeridaNoSemestre Int Text
    | AdiadaPorCargaHoraria Int
    | Bloqueada [MotivoBloqueio]
    | ForaDoEscopoTCC
    deriving (Show, Eq, Generic, ToJSON)

data ExplicacaoDisciplina = ExplicacaoDisciplina
    { expDisciplina :: Disciplina
    , expStatus     :: StatusPlanejamento
    , expResumo     :: Text
    } deriving (Show, Eq, Generic, ToJSON)

data DiffRota = DiffRota
    { diffSemestresDelta       :: Int
    , diffResumo               :: Text
    , diffSuposicoesQuebradas  :: [Text]
    , diffEntraramProximoSem   :: [Text]
    , diffSairamProximoSem     :: [Text]
    } deriving (Show, Eq, Generic, ToJSON)

data RotaCompleta = RotaCompleta
    { rotaSemestres            :: [SemestrePlanejado]
    , rotaSemestreDesbloqueio  :: Maybe Int
    , rotaSemestreConclusaoTCC :: Maybe Int
    , rotaSemestreCursoTotal   :: Maybe Int
    , rotaExplicacoes          :: [ExplicacaoDisciplina]
    , rotaAvisosIncerteza      :: [Text]
    , rotaDiffAnterior         :: Maybe DiffRota
    } deriving (Show, Eq, Generic, ToJSON)

data ErroValidacao
    = CurriculoVazio
    | PreRequisitosFantasmas [DisciplinaID]
    | PreRequisitosDuplicados [(DisciplinaID, [DisciplinaID])]
    | CicloDetectado
    | EtapasTCCInvalidas [DisciplinaID]
    | CargaInsuficienteParaDisciplina DisciplinaID Text Int Int
    deriving (Show, Eq, Generic, ToJSON)