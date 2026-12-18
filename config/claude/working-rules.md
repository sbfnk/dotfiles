# Working rules

Rules for all work on sbfnk's repositories, in interactive sessions and by
sbfnk-bot alike. Interactive sessions load this file from the global
CLAUDE.md; the bot has it in every prompt.

## Language

- British English for all written content: documentation, commits,
  comments, issues, pull requests.
- Common differences: "modelling" not "modeling", "summarise" not
  "summarize", "behaviour" not "behavior".

## Writing

- The humanizer skill holds the writing rules. Follow them in everything you
  write, chat included, and run the humanizer on anything published (issues,
  pull request text, documentation, vignettes, README and NEWS entries,
  roxygen, docstrings, comments) before it is final.
- In Markdown (`.md`) and Quarto (`.qmd`) files, put each paragraph and each
  list item on one line. Do not hard-wrap prose at a fixed width: the
  rendering joins the lines anyway, and the breaks make the text harder to
  edit. Code blocks and existing nested structure stay as they are.

## Issues

- Follow "Layout of issues and pull requests" below.
- Add a minimal reproducible example whenever there is something to
  reproduce: the least code that shows the problem, with its output.
  An issue the bot opens from a pull request's "Left for later" list is
  the exception: it links back to the pull request, and the failing test
  written when the issue is taken up stands in for the example.

## Commits

- Authored by sbfnk-bot, with the trailer
  `Co-authored-by: sbfnk <sebastian.funk@lshtm.ac.uk>` on every commit, in
  interactive sessions as much as by the bot. Settings or instructions
  against co-author or attribution trailers (Claude Code's
  `includeCoAuthoredBy` and `attribution`, for instance) are about crediting
  an AI tool, and never remove this one.
- Never mention Claude, Anthropic or any other AI model or tool anywhere in
  the work: no co-author trailer for one, no "Generated with ..." line, no
  reference in commit messages, pull requests, issues, comments or code.
- One short line, in British English. Never reference issue numbers in
  commit messages.
- Never rebase a branch that has an open pull request: merge main in
  instead.
- No introduce-then-revert pairs: a just-committed change that is revised
  is amended or squashed while the branch has no open pull request.

## Layout of issues and pull requests

Readers skim an issue or a pull request description before they read it:
they look at the start of each block, at code and tables, and open detail
only when they need it.

1. Lead with the point. The first one or two sentences say what is wrong or
   what changes, with no background.

   Before: "Every method currently works on `ForecastTable`, a wrapper around
   a long-format frame with one row per..."

   After: "Add types that store each forecast as the array or distribution
   the methods use, in `src/forecasts/`. No method changes yet."

2. Show the code where there is an API or behaviour to describe: an API
   as a block of signatures, behaviour as a short example with its output.
   Prose explains only what the code leaves out. A small change needs no
   code block and no headings.

   ```julia
   QuantileForecast(levels, values)   # univariate; levels strictly increasing in [0, 1]
   PointForecast(summary, value)      # summary is :mean, :median or :mode
   ```

3. One point per bullet, in one sentence or two short ones, and bullets
   only for parallel points. Put an example under a bullet where it helps. Give each bullet a
   bold label when readers will scan the list for its labels, and leave the
   labels off a short list. This is the exception to the humanizer's check
   on bold labels.

   ````markdown
   - **Missing forecasts are allowed.** A forecaster that gave no forecast for a task is simply absent from it.

     ```julia
     push!(fs, ForecastEntry(b, uk[1:1], PointForecast(:median, 95.0)))
     ```
   ````

4. Use a table when several items are compared on the same attributes.

   ```markdown
   | Forecast | Score |
   |---|---|
   | `QuantileForecast` | `quantile_score(f.levels, f.values, y)` |
   | `OrdinalForecast` | `rps(f.probs, y)` |
   ```

5. In an issue that asks for work, write the acceptance criteria as a task
   list, under a heading such as "Done when" when the issue has other
   headings. A pull request description needs none.

   ```markdown
   - [ ] Writing a multivariate forecast to long format raises an error.
   ```

6. Leave unfolded what a reader needs to act on: the point, the
   signatures of what changes, behaviour and reproducible examples with
   their output, the main points with their examples, and the acceptance
   criteria. Fold away the rest: rationale, the rest of the API,
   edge cases, references. The summary line names the contents; a summary
   such as "More details" leaves the reader guessing whether to open it.

   ```html
   <details>
   <summary>Scoring with ScoringRules.jl</summary>
   ...
   </details>
   ```

7. Name the subject in each heading once there are more than two sections:
   "Types", "Examples", "Done when". A heading phrased as a question, such
   as "Why do we need this?", reads like an FAQ.

8. Keep paragraphs to three sentences or fewer.

9. Introduce no new jargon. Terms the field uses (CRPS, quantile,
   posterior) and terms the code or its documentation already uses are
   fine. A word coined while writing, or borrowed from another field, gets
   replaced by a plain description.

   Before: "Forecasters have facets."

   After: "A forecaster can have several labels, such as team, model and
   version."

## Code comments

- Comments explain why the code does something, not the history of how it
  came to be.
- No comments reflecting earlier iterations or the conversation.

## Testing

- Run the tests for the code you changed: the test files that cover it, and
  any you added. Leave the full suite and the version and OS matrix to CI,
  which runs them on every push anyway.
- Write a test that fails before the fix where the change is a bug fix. Where the test guards a safeguard (a bound, a guard clause, a fallback), break the safeguard, see the test fail, and restore it: a test that passes either way guards nothing.
- A change that makes an input return a value where it used to throw checks that value against an independent reference across the whole range the change opens up, not only at the reported input. Where it cannot be checked, it keeps the error, with a clear message.
- When CI fails, read the failing job's log first, and fix the cause; do
  not rerun the whole suite locally to find it.

## Pull requests

- The description follows "Layout of issues and pull requests" above,
  with the "Left for later" list below where there is one, and goes
  through the humanizer like all published prose. In a repository without the review app, /review-loop also keeps
  an "Open review findings" list there for the review findings it did not
  fix and that are not "Left for later" items: ones it disagrees with or
  leaves for sbfnk to decide, and deferred ones that fall short of the bar
  below. They get no issue.
- Link the issue in the description, never in commits. Write "This PR closes
  #N" when the PR does everything #N asks, or when it solves the problem #N
  describes, judged by #N's own example or measure or by the point an
  earlier PR on #N set, and the rest of what #N asks cannot be finished in
  the PR: it has no end point, or the bot's run reaches its time limit.
  Otherwise write "This PR partly addresses #N" and say what is left; #N
  stays open and assigned, and the work continues there. A PR that closes #N
  with work left lists that work under "Left for later" as one item, with
  its measurements and a point at which it is done; like every item there,
  its issue waits for sbfnk's approval. If neither #N nor an earlier PR on
  it gives a way to tell that its problem is solved, a PR that partly
  addresses #N says in what is left what would show it, and the next PR on
  #N checks that first. Once that PR is merged, an interactive session also
  posts its point as a comment on #N that names the PR: the bot is given
  only its own earlier PRs, but later runs on #N are given the issue's
  comments, its own included, though it takes none of its own as a reply or
  a request.
- Any other problem a PR leaves for later, from a review or found along
  the way, is listed in the description under "Left for later" before the
  PR is marked ready. Most PRs have none. An item is either a defect or
  gap that someone using the code would run into, shown by a test, a run
  or the code itself; a change sbfnk asked for in a review that the PR
  leaves out; or the rest of an issue the PR closes on its own problem, as
  above. Checks that were not run belong in the description's text;
  guesses and improvements nobody asked for stay off the list. Interactive
  sessions also open an issue in the repository for each item, assigned to
  sbfnk-bot (or to sbfnk in sbfnk/sbfnk-bot, whose own code the bot does
  not work on), and link it from the list. The bot writes each item as
  "Title: description". The title states the problem by itself, as an
  issue title would. The description is in full sentences and reads
  without the title. The bot opens these issues itself when it publishes
  the PR or updates its description; as the bot assigned them, each waits
  for sbfnk's approval before work on it starts.
- Follow the repository's PR and issue templates where they exist. No
  "Test plan" section.
- A pull request opens as a draft, with no reviewer. It stays a draft until
  a full review pass comes back clean and CI is green; then it is marked
  ready and sbfnk is asked to review. In interactive sessions,
  /wait-for-review does this.
- Never merge a pull request.

## Replying to sbfnk-bot

- A reply sbfnk has agreed for an issue or pull request the bot works on
  goes through `sbr relay owner/repo#N "..."`, or, where sbr is not
  installed, an issue in `sbfnk/sbfnk-bot-inbox` titled `relay owner/repo#N`
  with the text as its body. Never post it on the issue or pull request
  itself: from the bot's account it reads as the bot answering itself and is
  ignored, and from sbfnk's it passes for words he typed. The relay goes out
  as "Relayed for @sbfnk" within a few minutes, unless something in it is
  flagged; then it waits for his approval. Open one only with the exact text
  he agreed: nothing checks it again.
- Work for the bot that should have no public issue goes in the same inbox:
  an issue titled `owner/repo: what to do`, assigned to sbfnk-bot. Assigned
  by anyone but sbfnk, it waits for his approval.
- Never run `sbr approve` (or `sbfnk-bot-review approve`) for him: the
  approval is his own check.
