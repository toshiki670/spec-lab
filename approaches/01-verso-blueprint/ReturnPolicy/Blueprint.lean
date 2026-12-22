import Verso
import VersoManual
import VersoBlueprint
import VersoBlueprint.Commands.Graph
import VersoBlueprint.Commands.Summary
import ReturnPolicy.Original
import ReturnPolicy.Revised

open Verso.Genre
open Verso.Genre.Manual
open Informal

#doc (Manual) "返品ルールの仕様" =>

店舗の返品ルールを、日本語の説明とLeanの検査で書いた試作です。
題材も「仮に決めたルール」も架空のものです。

{include 0 ReturnPolicy.Original}
{include 0 ReturnPolicy.Revised}

{blueprint_graph}
{blueprint_summary}
