# Usage (from papers/, after compiling wellbeing_jhs_esm.tex and wellbeing_jhs.tex in build/): python3 submission/make_jhs_source.py submission/jhs_source
"""Build a self-contained, anonymized, comment-free LaTeX source of the JHS manuscript and a zip with its figures.
Run from papers/ after compiling wellbeing_jhs_esm.tex and wellbeing_jhs.tex in build/."""
import re, subprocess, os, shutil, zipfile, sys
out_dir = sys.argv[1]  # staging directory
os.makedirs(os.path.join(out_dir, "figures"), exist_ok=True)
# 1. Expand \input files (preamble, numbers, tables) and the bibliography (.bbl), emptying comments
tex = subprocess.run(["latexpand", "--empty-comments", "--expand-bbl", "build/wellbeing_jhs.bbl", "wellbeing_jhs.tex"],
                     capture_output=True, text=True, check=True).stdout
# 2. Remove remaining comments (latexpand leaves a bare '%'), keeping escaped \%
tex = re.sub(r"(?<!\\)%[^\n]*\n[ \t]*", "", tex)  # as in TeX, a comment also removes the end of line and the next line's leading spaces
# 3. Resolve the blind switch: drop its definition lines, keep the \ifblind (true) branches
tex = re.sub(r"\\newif\\ifblind\s*", "", tex)
tex = re.sub(r"\\blindtrue\s*", "", tex)
tex = re.sub(r"\\ifdefined\\forceblind\\blindtrue\\fi\s*|\\ifdefined\\forcenotblind\\blindfalse\\fi\s*", "", tex)
tok = re.compile(r"\\(if[a-zA-Z@]*|else|fi)(?![a-zA-Z@])")
def resolve_blind(t):
    while True:
        m = re.search(r"\\ifblind(?![a-zA-Z@])", t)
        if not m: return t
        depth, i, else_pos = 1, m.end(), None
        for k in tok.finditer(t, m.end()):
            w = k.group(1)
            if w.startswith("if"): depth += 1
            elif w == "fi":
                depth -= 1
                if depth == 0: end = k; break
            elif w == "else" and depth == 1: else_pos = k
        true_branch = t[m.end():(else_pos.start() if else_pos else end.start())]
        t = t[:m.start()] + true_branch + t[end.end():]
tex = resolve_blind(tex)
# 4. Hard-code the references to the Electronic Supplementary Material (Online Resource 1)
labels = dict(re.findall(r"\\newlabel\{([^}]*)\}\{\{([^}]*)\}", open("build/wellbeing_jhs_esm.aux").read()))
tex = re.sub(r"\\externaldocument\[ESM-\]\{[^}]*\}\s*", "", tex)
tex = re.sub(r"\\usepackage\{xr-hyper\}\s*", "", tex)
def esm(m):
    key = m.group(2)
    if key not in labels: raise KeyError(key)
    return ("(" + labels[key] + ")") if m.group(1) == "eqref" else labels[key]
tex = re.sub(r"\\(ref|eqref)\{ESM-([^}]*)\}", esm, tex)
# 5. Figures: flat folder figures/
def fig(m):
    src = os.path.normpath(m.group(2)); name = os.path.basename(src)
    shutil.copy(src, os.path.join(out_dir, "figures", name))
    return m.group(1) + "{figures/" + name + "}"
tex = re.sub(r"(\\includegraphics(?:\[[^\]]*\])?)\{([^}]*)\}", fig, tex)
# 6. Keep only the number macros used in the paper, and rename the macros and files that contain the author's name (double-blind review)
defs = list(re.finditer(r"^\\newcommand\{(\\[A-Za-z]+)\}\{.*\}\s*$", tex, flags=re.M))
body = tex
for d in defs: body = body.replace(d.group(0), "")
unused = [d for d in defs if not re.search(re.escape(d.group(1)) + r"(?![A-Za-z])", body)]
for d in unused: tex = tex.replace(d.group(0) + "\n", "", 1)
names_before = set(re.findall(r"\\[A-Za-z]+", tex))
tex = re.sub(r"(\\[A-Za-z]*)Fabre", lambda m: m.group(1) + "NewSurvey", tex)
assert len(set(re.findall(r"\\[A-Za-z]+", tex))) == len(names_before), "macro name collision after renaming"
for f in os.listdir(os.path.join(out_dir, "figures")):
    if "fabre" in f:
        new = f.replace("fabre", "new_survey"); os.rename(os.path.join(out_dir, "figures", f), os.path.join(out_dir, "figures", new))
        tex = tex.replace("figures/" + f, "figures/" + new)
tex = re.sub(r"(\\(?:label|ref|eqref)\{[^}]*?)fabre", lambda m: m.group(1) + "newsurvey", tex)
# 7. Tidy blank lines
tex = re.sub(r"\n[ \t]+\n", "\n\n", tex); tex = re.sub(r"\n{3,}", "\n\n", tex)
open(os.path.join(out_dir, "manuscript.tex"), "w").write(tex)
