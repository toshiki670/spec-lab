import Lean.Data.Html
import Confirm.Model

/-! 【共通】確認画面のHTML。案の名前は、答え終わるまで見せない。 -/

open Lean Common

namespace Confirm

/-- `Answers.lean` に書く形。 -/
def answerLine (s : List Given) (out : String) : String :=
  let given := ", ".intercalate <| s.map fun
    | .value a v => s!".value {a.quote} {v.quote}"
    | .num a n => s!".num {a.quote} {n}"
  "    { given := [" ++ given ++ "], out := " ++ out.quote ++ " }"

/-- 日数などの数だけが違い、結論が同じ場面を1行にまとめる。 -/
def groups (t : Topic) (d : Design) : List (String × String × List (List Given)) :=
  t.shared.foldl (init := []) fun acc s =>
    let words := "・".intercalate <| s.filterMap fun
      | .value _ v => some v
      | .num .. => none
    let out := (answer d s).getD ""
    match acc.find? fun (w, o, _) => w == words && o == out with
    | none => acc ++ [(words, out, [s])]
    | some _ => acc.map fun (w, o, ss) => if w == words && o == out then (w, o, ss ++ [s]) else (w, o, ss)

def numbers (d : Design) (ss : List (List Given)) : String :=
  "、".intercalate <| ss.map fun s => "・".intercalate <| (s.filter fun
    | .num .. => true
    | .value .. => false).map (·.label d)

def css : String := "
body{margin:0 auto;max-width:44rem;padding:1.5rem 1rem 4rem;color:#1f2933;background:#fff;font:16px/1.8 system-ui,sans-serif}
h1{font-size:1.5rem;margin:0}h2{font-size:1.15rem;margin:2.5rem 0 0}p{margin:.3rem 0}
blockquote{margin:.5rem 0;padding:.4rem 1rem;border-left:4px solid #9aa5b1}
fieldset{border:1px solid #cbd2d9;border-radius:8px;margin:1rem 0;padding:.6rem 1rem 1rem}legend{font-weight:600;padding:0 .3rem}
label{display:inline-block;margin:.3rem .5rem 0 0;padding:.4rem .8rem;border:1px solid #9aa5b1;border-radius:6px;cursor:pointer}
label:has(:checked){border-color:#1d5fbf;background:#e6effb}
table{border-collapse:collapse;width:100%}th,td{text-align:left;padding:.4rem .3rem;border-bottom:1px solid #d5dbe1}th{font-size:.8rem;color:#52606d}
td label{margin:0;padding:.1rem .6rem}#result{border:2px solid #1d5fbf;border-radius:8px;padding:1rem;margin-top:1rem}
textarea{width:100%;height:9rem;box-sizing:border-box;font:12px/1.5 monospace}
"

def js : String := "
const D=JSON.parse(document.getElementById('data').textContent),R=document.getElementById('result');
const P=(t,b)=>{const e=document.createElement(b?'strong':'p');e.textContent=t;if(!b)return e;const p=document.createElement('p');p.append(e);return p};
function update(){
 const a=D.questions.map((q,i)=>document.querySelector('input[name=q'+i+']:checked')?.value);
 const done=document.getElementById('done').checked,wrong=[...document.querySelectorAll('.wrong')].map(x=>x.checked);
 const left=a.filter(x=>x===undefined).length+(done?0:1);
 if(left){R.replaceChildren(P('あと'+left+'か所の回答が必要です。'));return}
 const unsure=a.filter(x=>x==='').length;
 const ok=wrong.some(x=>x)?[]:D.candidates.filter(c=>a.every((x,i)=>x===''||x===c.answers[i]));
 const out=[];
 if(!ok.length)out.push(P('どの案も、回答と合いません。',1),P('用意した読み方に、あなたの意図が入っていません。案を作り直す必要があります。'));
 else if(ok.length>1)out.push(P('まだ1つに絞れません。',1),P('残っている案：'+ok.map(c=>c.name).join('／')));
 else out.push(P('あなたの意図に合う案',1),P(ok[0].name));
 if(unsure)out.push(P('「決められない」が'+unsure+'件あります。未決事項として扱います。'));
 const lines=[];a.forEach((x,i)=>{if(x)lines.push(D.questions[i][x])});D.shared.forEach((s,i)=>{if(!wrong[i])lines.push(...s)});
 const t=document.createElement('textarea');t.readOnly=true;t.value='('+JSON.stringify(D.file)+', [\\n'+lines.join(',\\n')+'])';
 out.push(P('回答の記録（この文字をチャットに貼ると、Answers.leanに記録できます）'));
 if(wrong.some(x=>x))out.push(P('「違う」とした場面は'+D.sharedNames.filter((_,i)=>wrong[i]).join('、')+'です。'));
 out.push(t);R.replaceChildren(...out)}
document.addEventListener('change',update);update();
"

def Topic.page (t : Topic) (as : List Answer) : String :=
  match t.designs.head? with
  | none => ""
  | some d =>
  let outs := d.outcomes.map (·.name)
  let qs := t.questions
  let gs := groups t d
  let mistakes := t.mistakes
  let data := json% {
    file: $t.file,
    questions: $(qs.map fun s => Json.mkObj (outs.map fun o => (o, Json.str (answerLine s o)))),
    shared: $(gs.map fun (_, o, ss) => ss.map (answerLine · o)),
    sharedNames: $(gs.map fun (w, _, ss) => s!"「{w}・{numbers d ss}」"),
    candidates: $(t.candidates.map fun c => json% {
      name: $c.name, answers: $(qs.map fun s => (answer c.design s).getD "") })
  }
  let questions : List Html := qs.zipIdx.map fun (s, i) =>
    let button (value text : String) : Html := html%{
      <label><input type="radio" name={s!"q{i}"} value={value}/> {.text text}</label>}
    let buttons : List Html := outs.map (fun o => button o o) ++ [button "" "決められない"]
    html%{<fieldset><legend>{s!"質問{i + 1}"}</legend><p>{t.sentence s}</p>{... buttons}</fieldset>}
  let shared : List Html := gs.map fun (w, o, ss) => html%{
    <tr><td>{w}</td><td>{numbers d ss}</td><td>{o}</td>
      <td><label><input type="checkbox" class="wrong"/> 違う</label></td></tr>}
  let numberName := "・".intercalate <| t.axes.filterMap fun a => match a.values with
    | .number .. => some a.name
    | .choice _ => none
  let status := if !({ t with current := none }.problems as).isEmpty then "まだ確かめ終えていません。"
    else if (t.problems as).isEmpty then "回答は記録済みで、意図は1つに決まっています。"
    else "回答は記録済みで、意図は1つに決まっています。ただし、今の仕様はまだ回答と合っていません。"
  let mistakeList : List Html := mistakes.map fun (m : String) => html%{<li>{m}</li>}
  let main : Html := if mistakes.isEmpty then html%{
      <h2>場面ごとに答える</h2>
      <p>あなたなら、どうしますか。</p>
      {... questions}
      <h2>まとめて確かめる</h2>
      <p>次の結論で合っていますか。違うものがあれば「違う」に印を付けてください。</p>
      <table>
        <thead><tr><th>場面</th><th>{numberName}</th><th>結論</th><th></th></tr></thead>
        <tbody>{... shared}</tbody>
      </table>
      <p><label><input type="checkbox" id="done"/> 全部見た</label></p>
      <h2>結果</h2>
      <div id="result"></div>
      <script type="application/json" id="data">{Html.raw (data.compress.replace "</" "<\\/")}</script>
      <script>{Html.raw js}</script>}
    else html%{<h2>案の書き方に誤りがあります</h2><ul>{... mistakeList}</ul>}
  let page := html%{
    <html lang="ja">
      <head>
        <meta charset="utf-8"/>
        <meta name="viewport" content="width=device-width, initial-scale=1"/>
        <title>{s!"{t.title}の確認"}</title>
        <style>{Html.raw css}</style>
      </head>
      <body>
        <h1>{s!"{t.title}の確認"}</h1>
        <p>もとの言葉：</p>
        <blockquote>{t.source}</blockquote>
        <p>{status}</p>
        {main}
      </body>
    </html>}
  "<!DOCTYPE html>\n" ++ page.render ++ "\n"

end Confirm
