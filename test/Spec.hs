module Main (main) where

import Test.Hspec
import UnifySpec (uSpec)
import UnifyPropertySpec (uPropSpec)
import FreezePropertySpec (fPropSpec)
import GeneralizeSpec (gSpec)
import FreezeSpec (fSpec)
import ForallSpec (forallSpec)
import ExamplesSpec (eSpec)
import GuideSpec (guideSpec)
import ReferenceManualSpec (referenceManualSpec)
import SpanSpec (spanSpec)
import DiagnosticSpec (dSpec)
import ParserSpec (pSpec)
import DocsSpec (docsSpec)
import SuggestSpec (sSpec)
import BuiltinSpec (bSpec)
import ImportSpec (iSpec)
import ForeignSpec (foreignSpec)
import QualifiedSpec (qSpec)
import BenchmarkSpec (benchSpec)
import ConformanceSpec (conformanceSpec)
import AvSpec (avSpec)
import ConfigSpec (configSpec)
import WarningSpec (warningSpec)
import IlynSpec (ilynSpec)
import BamseBuildSpec (bamseBuildSpec)
import BamseGenSpec (bamseGenSpec)
import BamseLoadSpec (bamseLoadSpec)
import BamseSpec (bamseSpec)
import TrollSpec (trollSpec)
import CliSpec (cliSpec)
import ColorSpec (colorSpec)
import CompletionsSpec (completionsSpec)
import FormatSpec (formatSpec)
import PhaseSpec (phaseSpec)
import StdlibSpec (stdlibSpec)
import StdlibVmSpec (stdlibVmSpec)
import StdlibPackagesSpec (stdlibPackagesSpec)
import InitSpec (initSpec)
import LspPositionSpec (lspPositionSpec)
import LspAnalysisSpec (lspAnalysisSpec)
import LspSemanticTokensSpec (lspSemanticTokensSpec)
import LspStdlibCacheSpec (lspStdlibCacheSpec)
import LspServerSpec (lspServerSpec)
import VersionSpec (versionSpec)
import MorkoNameSpec (morkoNameSpec)
import MorkoManifestSpec (morkoManifestSpec)
import MorkoLockSpec (morkoLockSpec)
import MorkoIndexSpec (morkoIndexSpec)
import MorkoResolveSpec (morkoResolveSpec)
import MorkoToolSpec (morkoToolSpec)
import MorkoCacheSpec (morkoCacheSpec)
import MorkoPageSpec (morkoPageSpec)
import MorkoRegistrySpec (morkoRegistrySpec)
import MorkoFetchSpec (morkoFetchSpec)
import MorkoProjectSpec (morkoProjectSpec)
import MorkoEditSpec (morkoEditSpec)
import MorkoCliSpec (morkoCliSpec)
import MorkoListSpec (morkoListSpec)
import MorkoIndexRepoSpec (morkoIndexRepoSpec)
import MorkoSiteSpec (morkoSiteSpec)
import MorkoJsonSpec (morkoJsonSpec)
import MorkoTarSpec (morkoTarSpec)
import MorkoPublishSpec (morkoPublishSpec)
import LoaderPackageSpec (loaderPackageSpec)
import EditorGrammarSpec (editorGrammarSpec)

main :: IO ()
main = hspec $ do
  describe "unification" uSpec
  describe "unification properties" uPropSpec
  describe "freezing properties" fPropSpec
  describe "generalisation" gSpec
  describe "freezing" fSpec
  describe "forall" forallSpec
  describe "examples" eSpec
  describe "guide" guideSpec
  describe "reference manual" referenceManualSpec
  describe "spans" spanSpec
  describe "diagnostics" dSpec
  describe "syntax" pSpec
  describe "documentation comments" docsSpec
  describe "suggestions" sSpec
  describe "builtins" bSpec
  describe "imports" iSpec
  describe "foreign" foreignSpec
  describe "qualified names" qSpec
  describe "Av" avSpec
  describe "CLI" cliSpec
  describe "colour" colorSpec
  describe "completions" completionsSpec
  describe "fmt" formatSpec
  describe "config" configSpec
  describe "unused warnings" warningSpec
  describe "ilyn" ilynSpec
  describe "bamse" bamseSpec
  describe "bamse build" bamseBuildSpec
  describe "bamse code generation" bamseGenSpec
  describe "bamse load" bamseLoadSpec
  describe "troll" trollSpec
  describe "phases" phaseSpec
  describe "standard library" stdlibSpec
  stdlibVmSpec
  stdlibPackagesSpec
  initSpec
  describe "lsp positions" lspPositionSpec
  describe "lsp analysis" lspAnalysisSpec
  describe "lsp semantic tokens" lspSemanticTokensSpec
  describe "lsp stdlib cache" lspStdlibCacheSpec
  describe "lsp server" lspServerSpec
  versionSpec
  morkoNameSpec
  morkoManifestSpec
  morkoLockSpec
  morkoIndexSpec
  morkoResolveSpec
  morkoToolSpec
  morkoCacheSpec
  morkoPageSpec
  morkoRegistrySpec
  morkoFetchSpec
  morkoProjectSpec
  morkoEditSpec
  morkoCliSpec
  morkoListSpec
  morkoIndexRepoSpec
  morkoSiteSpec
  morkoJsonSpec
  morkoTarSpec
  morkoPublishSpec
  loaderPackageSpec
  editorGrammarSpec
  describe "benchmark graphs" benchSpec
  describe "conformance" conformanceSpec
