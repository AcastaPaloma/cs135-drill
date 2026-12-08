# cs135 drill

Question drill for UWaterloo CS135 (Fall 2026). The problem is on the left and you write Racket on the right. Every answer is graded by real Racket in the course's teaching languages (Beginning Student → Intermediate Student with lambda), with DrRacket-style output (`true` / `false` / `empty`, `(list …)`).

**706 verified questions** across L01–L23, from slides, assignments (adapted), the sample midterm, post-mortem traps, final-exam-style sets, and originals. Over 480 of them cover post-midterm material. Plus generated ones without limit:

- **code**: write the function. Hidden tests run, plus your own `check-expect`s.
- **predict**: type the value, or `error`.
- **step**: write every substitution step, using the course's exact stepping rules (including `local` renaming and lambda).
- **mcq / text**: running times, contracts, concepts.
- **gen**: an endless supply of random predict/step questions, with answers computed by Racket.
- **notes**: a TLDR for each lecture, with clean Racket.

## Run

1. Install Racket from [racket-lang.org](https://racket-lang.org). The regular DrRacket install includes everything needed.
2. Clone:
   ```bash
   git clone https://github.com/AcastaPaloma/cs135-drill.git
   cd cs135-drill
   ```
3. Start:
   - macOS: double-click `start.command`, or run `./start.command`
   - Linux/Windows: `racket racket/server.rkt`, then open http://localhost:8135

## Use

| | |
|---|---|
| `L 01 → 17` | cumulative lecture range (set both to one lecture to drill just that one) |
| `code predict step mcq text gen` | question types on/off |
| ⌘↵ / Ctrl↵ | run; press again after passing to get the next question |
| ⌥N | skip |
| Tab | re-indent line · ⌘/ toggles comments |
| `tldr` | jumps to that lecture's notes |

Questions you fail come back more often. Progress is stored in `progress.json`, which is not committed.

## Add questions

See [`bank/FORMAT.md`](bank/FORMAT.md). Check the bank with:

```bash
racket racket/check-bank.rkt            # every file, every solution against every test
racket racket/trace.rkt isl "(define (f x) (local [(define y (* x 2))] (+ y 1)))" "(f 3)"   # preview a step trace
```

## Sharing

The repo is **private**. To give a friend access, add them as a collaborator:

```bash
gh repo edit AcastaPaloma/cs135-drill --add-collaborator THEIR_GITHUB_NAME   # or: Settings → Collaborators
```

Before making it public, keep in mind that some questions are adapted from this term's assignments and come with solutions. CS135's academic-integrity rules forbid sharing assignment solutions. No course PDFs are included.
