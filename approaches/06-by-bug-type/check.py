#!/usr/bin/env python3
"""バグの種類ごとの仕組みを順に動かす。

python3 check.py                  種類1～4と6、新しい機能の確認もれを検査する
python3 check.py changes <版>     種類5。Gitの版か、変更前のフォルダと比べ、結果が変わった場面を出す
"""
import collections, io, itertools, math, pathlib, re, subprocess, sys, tarfile

HERE = pathlib.Path(__file__).resolve().parent


def run(*cmd, cwd=HERE, **kw):
    return subprocess.run(cmd, cwd=cwd, capture_output=True, text=True, **kw)


def surface():
    """実装の入口（公開した関数）と、選べるもの（公開した種類）を、ソースから拾う。"""
    found = []
    for f in sorted((HERE / "src").rglob("*.rs")):
        if f.name in ("main.rs", "lib.rs", "words.rs"):
            continue
        text = re.sub(r"//.*", "", f.read_text())
        owner = ""
        for m in re.finditer(r"^impl(?:<[^>]*>)?\s+(?:.* for )?(\w+)|^\}|pub (?:const )?fn ([^{;]+)|pub enum (\w+) \{(.*?)\n?\}", text, re.M | re.S):
            impl, fn, enum, body = m.groups()
            if impl:
                owner = impl + "::"
            elif fn:
                found.append(f"{f.stem}::{owner}" + " ".join(fn.split()))
            elif enum:
                variants = re.findall(r"(\w+)(?:\s*\([^)]*\)|\s*\{[^}]*\})?\s*(?:,|$)", body)
                found += [f"{f.stem}::{enum}::{v}" for v in variants]
            else:
                owner = ""
    return found


def features():
    """新しい機能が features.txt に載り、決めたことに人が答えているか。"""
    text = (HERE / "features.txt").read_text()
    listed = set(re.findall(r"^  (\S.*)$", text, re.M))
    now = surface()
    out = [f"載っていない：{s}" for s in now if s not in listed] + [f"実装にない：{s}" for s in listed - set(now)]
    for block in re.split(r"^## ", text, flags=re.M)[1:]:
        title, notes = block.splitlines()[0], re.findall(r"^- \[(.*?)\] (.*)$", block, re.M)
        if not notes:
            out.append(f"「{title}」に、自分で決めたことが書かれていない")
        out += [f"「{title}」{'未決' if mark == '未決' else '読めない印'}：{note}" for mark, note in notes if mark != "よい"]
    return sorted(out)


def untried(output):
    """決まりの検査で、一度も成功していない操作。"""
    tried = set(re.findall(r"\w+", " ".join(re.findall(r"成功した操作：(.*)", output))))
    return [s for s in surface() if re.match(r"guard::(Act|Op)::", s) and s.split("::")[-1] not in tried]


def check():
    build = run("cargo", "clippy", "-q", "--lib", "--bins")
    if build.returncode:
        lint = "clippy::" in build.stderr or "overflow" in build.stderr
        print("× 種類1 動作の誤り" if lint else "× 種類2 構造の誤り（コンパイルできない）")
        print("\n".join("   " + l for l in build.stderr.splitlines() if l.startswith("error") and "could not" not in l))
        return 1
    print("○ 種類1 動作の誤り、種類2 構造の誤り")
    failed = 0
    for kind, name in [("種類3 一般的な決まり", "rules"), ("種類4 外部との約束", "partner"), ("種類6 人の答え", "answers")]:
        t = run("cargo", "test", "-q", "--test", name, "--", "--nocapture")
        out = t.stdout + t.stderr
        if name == "rules" and "could not compile" not in out and (missing := untried(out)):
            failed = 1
            print(f"× {kind}\n" + "\n".join(f"   決まりの検査で一度も成功していない操作：{s}" for s in missing))
            if not t.returncode:
                continue
        print(("× " if t.returncode else "○ ") + kind)
        if t.returncode and "could not compile" in out:
            failed = 1
            print("   検査をコンパイルできない。新しい操作の働きを、決まりの検査に書いてください。")
            print("\n".join("   " + l for l in out.splitlines() if re.match(r"error\[", l)))
        elif t.returncode:
            failed = 1
            names = sorted(set(re.findall(r"^    (\w+)$", out, re.M))) if name != "answers" else []
            detail = [l for l in out.splitlines() if "人の答えは「" in l]
            print("\n".join("   " + l for l in names + detail[:5]) or out[-1500:])
    todo = features()
    print(("× " if todo else "○ ") + "新しい機能の確認もれ")
    print("\n".join("   " + l for l in todo[:30]), end="\n" if todo else "")
    return 1 if todo else failed


def results(folder):
    """場面はいつも今の版から作り、同じ場面を両方の版に答えさせる。"""
    b = run("cargo", "build", "-q", cwd=folder)
    if b.returncode:
        sys.exit("コンパイルできません。\n" + b.stderr)
    scenes = run("target/debug/shop", "scenes").stdout
    return run("target/debug/shop", cwd=folder, input=scenes).stdout.splitlines()


def changes(old):
    if not pathlib.Path(old).is_dir():
        name, old = old, HERE / ".work" / "old"
        old.mkdir(parents=True, exist_ok=True)
        data = subprocess.run(["git", "archive", name, "."], cwd=HERE, capture_output=True)
        if data.returncode:
            sys.exit(data.stderr.decode())
        tarfile.open(fileobj=io.BytesIO(data.stdout)).extractall(old, filter="data")
    if run("cargo", "build", "-q").returncode:
        sys.exit("今の版をコンパイルできません。先に check.py を実行してください。")
    before, after = results(old), results(HERE)
    if not before or len(before) != len(after):
        sys.exit("場面の数が前後で違います。")
    # 言葉の組み合わせごとに「数 → 結果」を集め、結果の出方がまったく同じ組み合わせを1つにまとめる。
    combos = collections.OrderedDict()
    for b, a in zip(before, after):
        if a != b:
            scene, was = b.split(" => ")
            words = scene.split(" ")
            shape = tuple(k for k, _ in itertools.groupby("#" if re.search(r"\d", w) else w for w in words))
            nums = " ".join(w for w in words if re.search(r"\d", w))
            combos.setdefault(shape, []).append((nums, was, a.split(" => ")[1], scene))
    groups = collections.OrderedDict()
    for shape, rows in combos.items():
        groups.setdefault((shape[0], tuple(r[:3] for r in rows)), []).append((shape, rows))
    print(f"{len(before)}場面のうち{sum(map(len, combos.values()))}場面で結果が変わりました。確かめる変化は{len(groups)}組です。")
    for (form, _), members in groups.items():
        shapes = [m[0] for m in members]
        columns = [list(dict.fromkeys(c)) for c in zip(*shapes)] if len(set(map(len, shapes))) == 1 else []
        whole = columns and math.prod(map(len, columns)) == len(shapes)
        name = " ".join("／".join(c) for c in columns) if whole else "、".join(" ".join(s) for s in shapes[:4]) + (f" ほか{len(shapes) - 4}通り" if len(shapes) > 4 else "")
        print(f"■ {name}")
        kinds = collections.OrderedDict()
        for row in members[0][1]:
            kinds.setdefault((re.sub(r"\d+", "#", row[1]), re.sub(r"\d+", "#", row[2])), []).append(row)
        for rows in kinds.values():
            single = len(rows) > 1 and all(re.fullmatch(r"\d+", r[0]) for r in rows)
            rows.sort(key=lambda r: int(r[0]) if single else (len(r[0]), r[0]))
            for k, (_, was, now, scene) in enumerate([rows[0], rows[-1]] if single else rows[:1]):
                print(f"   {scene}：前「{was}」→ 後「{now}」" + (f"（{len(rows)}場面）" if k == 0 and len(rows) > 1 else ""))
    return 0


if __name__ == "__main__":
    args = sys.argv[1:]
    sys.exit(changes(args[1]) if args[:1] == ["changes"] and len(args) == 2 else check() if not args else print(__doc__) or 2)
