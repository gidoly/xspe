# How a change lands

## Index

* [In short](#in-short)
* [Reading](#reading)
* [The train: on demand](#the-train-on-demand)
* [Plan groups: the release candidates](#plan-groups-the-release-candidates)
  * [What goes into a group](#what-goes-into-a-group)
  * [From the closing to `main`](#from-the-closing-to-main)
* [What holds a change, and what does not](#what-holds-a-change-and-what-does-not)
* [Red on `main`](#red-on-main)
* [Written by hand](#written-by-hand)

## In short

1. The author tests the change, writes what ran and what did not, and adds `needs-review`.
2. One other person reads it, writes `lands at <commit>` on the pull request, and adds `train-next`.
3. The next train takes it. It goes at once, not at an hour.
4. A change to a file that the plan searches read goes into a plan group, which is this project's release candidate.

Nobody lands their own work without a reader. The coordinator (Aogo) merges, and wakes up when something is red.

## Reading

Two people see each change: its author and one reader. The author's tests are not run again; the reader looks for what the author could not see:
a planted fault, another machine, another guest that shares the file.

- **Claim it first:** one line, `reading at <commit>`, so that no two people read the same.
- **The verdict names the commit:** `lands at <commit>`. It is true for that head only. After a new push somebody looks at what changed.
- **A finding has a file, a line and how it shows.** "This looks odd" is a question, and welcome as one.
- **Ask of each file: what would a second machine need, to have this too?** A few lines of facts is good. A copy of the file is a finding.

| Label | Meaning |
|---|---|
| `needs-review` | ready, and nobody has read it |
| `train-next` | read, the verdict is on the pull request, the next train takes it |
| `plan-group` | for the next release candidate; the verdict is enough, no `train-next` |
| `needs-hw-ps3`, `needs-hw-rdna4`, `needs-hw-pascal`, `needs-hw-windows` | somebody with that hardware has to run what the text names |

## The train: on demand

A watcher looks each minute for pull requests that have `train-next` and a verdict for their head. It takes all of them together:

1. each one is rebased on the sum of those before it; one that conflicts stays behind;
2. a file that a plan search reads stops it: that one belongs in a plan group;
3. GitHub's machines check the sum: the Lisp of every kind of machine, and a configure on FreeBSD;
4. green: all of them merge, by rebase, each with its author. Red: none of them does, and the coordinator looks.

This takes about six minutes. There is no hour to wait for. With few changes a day an hour can be given again.

## Plan groups: the release candidates

A kit's translations are not written, they are searched for and proved ([isel.md](isel.md)). A search is kept under the names of all that it read. So
a change in one such file, a comment is sufficient, makes the searches of its machines run again, for everybody who builds. Ten such changes on ten
days cost ten searches. In a group they cost one.

So a group is a release candidate: the changes are laid together, the sum is tested as a whole, and what is not ready waits for the next one.

### What goes into a group

`src/isel/`, most of `src/core/`, the descriptions in `src/isa/`, and ctil itself (`tools/ctil`, `tools/btil`). `gen/*.bulk` in a build tree lists the
files that the searches of that machine read. Do not change such a file in a pull request that does not need it.

A group has a closing time, and it closes when what fits is ready. It does not wait for the slowest change. A change without its reader or its tests at
that time goes into the next group.

### From the closing to `main`

1. **The sum:** all members on today's `main`, in an order that conflicts least. What needs its author goes back.
2. **The search:** GitHub's machines search the plans of all kits for each processor that has prices, and a second machine with an empty cache builds
   from the result and must get the same bytes.
3. **Before and after:** the plans of each machine against those of `main`. A plan that is lost or dearer has one cause, and that cause is named.
   Some instructions lost for a description in place of handwork are accepted, and stand in an issue.
4. **The tests** of the sum, with those of guests that share the changed files.
5. **It lands** as one pull request, with each commit's own author, and the members are closed with the names of their commits.
6. **The plan sets are published.** From then on a build takes them and proves them, in place of a search. Until then a build of `main` searches.

A member that turns the sum red is taken out. The group does not wait for its repair.

## What holds a change, and what does not

A change is held if it loses a user's data, hangs a machine or a card, gives away something private, gives a wrong result without a word, or breaks the
build for others. All else is a line on the pull request or an issue with an owner, and the change lands. A hundred corrections with one small fault are
worth more on `main` than in a branch.

## Red on `main`

`main` does not have to be green all the time, but nobody has to guess. #4338 is pinned: each test that is red on `main`, where, why, and who repairs it.
Look there first. A test that is red for you and is not in the list is worth a message.

## Written by hand

The rule is to describe and to derive. A first way may be written by hand, to pave the road. Then it says so, in one line at the head of the file or above
the form:

```
;;; BY HAND (#4373): the N64's link to an SPU. Wanted: DEFUNIT.
```

The line names the issue that takes it away and what it is to become. `git grep 'BY HAND ('` is the list. No script can tell handwork from facts, so
somebody reads what landed since the last group, with each group.
