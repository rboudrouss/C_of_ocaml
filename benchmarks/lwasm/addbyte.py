import os, re, sys

# Adds the byte mode to the executables and tests of the dune files under the
# given directories
STANZA = re.compile(r'\((executables?|tests?)\b')

def find_close(s, i):
    depth = 0
    j = i
    in_str = False
    while j < len(s):
        c = s[j]
        if in_str:
            if c == '\\':
                j += 1
            elif c == '"':
                in_str = False
        elif c == '"':
            in_str = True
        elif c == ';' :
            k = s.find('\n', j)
            j = len(s) if k < 0 else k
            continue
        elif c == '(':
            depth += 1
        elif c == ')':
            depth -= 1
            if depth == 0:
                return j
        j += 1
    return len(s) - 1

def patch(text):
    out = []
    i = 0
    for m in STANZA.finditer(text):
        if m.start() < i:
            continue
        # only toplevel stanzas
        line_start = text.rfind('\n', 0, m.start()) + 1
        if text[line_start:m.start()].strip():
            continue
        end = find_close(text, m.start())
        body = text[m.start():end]
        mm = re.search(r'\(modes\b([^)]*)\)', body)
        if mm:
            modes = mm.group(1)
            if 'byte' not in modes.split():
                body = body[:mm.start()] + '(modes byte' + modes + ')' + body[mm.end():]
        else:
            body = body + ' (modes byte exe)'
        out.append(text[i:m.start()])
        out.append(body)
        i = end
    out.append(text[i:])
    return ''.join(out)

if sys.argv[1:2] == ['--file']:
    t = open(sys.argv[2]).read()
    open(sys.argv[2], 'w').write(patch(t))
    sys.exit(0)

for root in sys.argv[1:]:
    for d, dirs, files in os.walk(root):
        dirs[:] = [x for x in dirs if not x.startswith(('_build', '.git', '_opam'))]
        if 'dune' in files:
            p = os.path.join(d, 'dune')
            t = open(p).read()
            n = patch(t)
            if n != t:
                open(p, 'w').write(n)
