#!/usr/bin/env python3
"""バグの種類ごとの仕組みを順に動かす。

python3 check.py                  種類1～4と6を検査する
python3 check.py changes <版>     種類5。Gitの版か、変更前のフォルダと比べ、結果が変わった場面を出す
"""
import collections, pathlib, re, subprocess, sys, tarfile, io

HERE = pathlib.Path(__file__).resolve().parent


def run(*cmd, cwd=HERE, **kw):
    return subprocess.run(cmd, cwd=cwd, capture_output=True, text=True, **kw)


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
        t = run("cargo", "test", "-q", "--test", name)
        out = t.stdout + t.stderr
        print(("× " if t.returncode else "○ ") + kind)
        if t.returncode:
            failed = 1
            names = sorted(set(re.findall(r"^    (\S+)$", out, re.M))) if name != "answers" else []
            detail = [l for l in out.splitlines() if "人の答えは「" in l]
            print("\n".join("   " + l for l in names + detail[:5]) or out[-1500:])
    return failed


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
    # 数だけが違う場面は、同じ変化としてまとめる。
    groups = collections.OrderedDict()
    for b, a in zip(before, after):
        if a != b:
            scene, was = b.split(" => ")
            now = a.split(" => ")[1]
            key = re.sub(r"\S*\d\S*( \S*\d\S*)*", "#", scene), re.sub(r"\d+", "#", was), re.sub(r"\d+", "#", now)
            groups.setdefault(key, []).append((scene, was, now))
    print(f"{len(before)}場面のうち{sum(map(len, groups.values()))}場面で結果が変わりました。確かめる変化は{len(groups)}種類です。")
    for items in groups.values():
        items.sort(key=lambda i: (len(i[0]), i[0]))
        # 数が1つだけの場面は両端を、ほかは一番短い場面を見せる。
        single = len(re.findall(r"\d+", items[0][0])) == 1 and len(items) > 1
        for scene, was, now in [items[0], items[-1]] if single else items[:1]:
            print(f"  {scene}：前「{was}」→ 後「{now}」" + (f"（同じ変化が{len(items)}場面）" if scene == items[0][0] else ""))
    return 0


if __name__ == "__main__":
    args = sys.argv[1:]
    sys.exit(changes(args[1]) if args[:1] == ["changes"] and len(args) == 2 else check() if not args else print(__doc__) or 2)
