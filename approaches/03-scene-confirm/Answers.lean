import Confirm.Model

/-!
【人の回答】確認画面で答えた内容を記録する。

AIはこのファイルを推測で埋めない。人が答えたものだけを書く。
-/

open Common Confirm

def answers : List (String × List Answer) := [
  ("ReturnPolicy", [
  ]),
  ("ReturnPolicyChange", [
  ])]

def answersFor (t : Topic) : List Answer := (answers.lookup t.file).getD []
