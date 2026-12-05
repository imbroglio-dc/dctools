"""The `ownership` required check (spec §5): gather a PR's facts from GitHub, apply the rules, report.

Runs in GitHub Actions from the default branch's copy under .github/workflows/trust/. It reads the API
and never checks out or runs the PR's code.
"""

import json
import os
import sys

from . import config as cfg, rules, verify
from .github import GitHub, GitHubError

NULL_SHA = "0" * 40
# GitHub stops listing here without saying so: a list this long may be cut short, so the files or commits are read
# another way (the commits' trees, or a compare's pages).
PR_FILES_CAP = 3000
PR_COMMITS_CAP = 250
COMMIT_FILES_CAP = 3000
COMPARE_PAGE = 100


class Incomplete(Exception):
    """GitHub's listings cannot be trusted to show the whole PR, so the rules cannot judge it."""


def _names(entry):
    names = [entry["filename"]]
    if entry.get("previous_filename"):
        names.append(entry["previous_filename"])
    return names


def compare_commits(gh, repo, start, end):
    """Every commit `end` has that `start` lacks. One compare response stops at 250 commits; its pages go on, and
    `total_commits` says how many there are, so a short list is caught."""
    path, listed, page, total = f"/repos/{repo}/compare/{start}...{end}", [], 1, None
    while True:
        data = gh.get(path, {"per_page": COMPARE_PAGE, "page": page})
        batch = data.get("commits") or []
        if total is None:
            total = data.get("total_commits", len(batch))
        listed += batch
        if not batch or len(listed) >= total:
            break
        page += 1
    if len(listed) != total:
        raise Incomplete(f"compare {start[:7]}...{end[:7]} lists {len(listed)} of its {total} commits")
    return listed


def pushers_by_commit(gh, repo, branch, base):
    """Commit sha -> login of whoever first pushed it to `branch`, from the Activity API. A branch's creation
    pushed what `base` lacks. `base` is the PR's base commit, not its branch: after a merge the branch has the
    PR's commits, and a deleted base branch can't be compared at all."""
    found = {}
    events = gh.paginate(f"/repos/{repo}/activity", {"ref": f"refs/heads/{branch}", "direction": "asc"})
    for event in events:
        if event.get("activity_type") not in ("push", "force_push", "branch_creation"):
            continue
        before = event.get("before") or NULL_SHA
        start = base if before == NULL_SHA else before
        actor = (event.get("actor") or {}).get("login")
        for commit in compare_commits(gh, repo, start, event["after"]):
            found.setdefault(commit["sha"], actor)   # first push wins: a later event may list it again
    return found


def _tree(gh, repo, sha):
    """path -> (mode, object sha) of every file in commit `sha`."""
    commit = gh.get(f"/repos/{repo}/git/commits/{sha}")
    data = gh.get(f"/repos/{repo}/git/trees/{commit['tree']['sha']}", {"recursive": "1"})
    if data.get("truncated"):
        raise Incomplete(f"GitHub cut short the file tree of {sha[:7]}, so its changes can't be listed")
    return {e["path"]: (e.get("mode"), e.get("sha")) for e in data.get("tree", []) if e.get("type") != "tree"}


def tree_changes(gh, repo, old, new):
    """The paths whose content or mode differs between commits `old` (None: an empty tree) and `new`, from the two
    trees, which GitHub doesn't cap at 3000 files. A rename shows as both names."""
    before = _tree(gh, repo, old) if old else {}
    after = _tree(gh, repo, new)
    return tuple(sorted(path for path in before.keys() | after.keys() if before.get(path) != after.get(path)))


def _commit_files(gh, repo, sha):
    """(the files a commit changes, its author's login, its committer's login). A login is None when GitHub ties
    the commit's email to no account. `paginate` keeps only the file pages, so the commit's own fields come from
    one more read of its first page. Past GitHub's cap the files come from the trees, against the first parent."""
    entries = gh.paginate(f"/repos/{repo}/commits/{sha}", key="files")
    commit = gh.get(f"/repos/{repo}/commits/{sha}")
    author, committer = ((commit.get(role) or {}).get("login") for role in ("author", "committer"))
    if len(entries) >= COMMIT_FILES_CAP:
        parents = [parent["sha"] for parent in commit.get("parents", [])]
        return tree_changes(gh, repo, parents[0] if parents else None, sha), author, committer
    return tuple(name for entry in entries for name in _names(entry)), author, committer


def gather(gh, repo, pr_event, config):
    number = pr_event["number"]
    head_repo = (pr_event["head"].get("repo") or {}).get("full_name")
    head, base = pr_event["head"]["sha"], pr_event["base"]["sha"]
    entries = gh.paginate(f"/repos/{repo}/pulls/{number}/files")
    if len(entries) >= PR_FILES_CAP:   # what the PR changes: its head against the merge base, as GitHub diffs it
        merge_base = gh.get(f"/repos/{repo}/compare/{base}...{head}", {"per_page": 1})["merge_base_commit"]["sha"]
        changed = tree_changes(gh, repo, merge_base, head)
    else:
        changed = tuple(name for entry in entries for name in _names(entry))
    shas = [c["sha"] for c in gh.paginate(f"/repos/{repo}/pulls/{number}/commits")]
    if len(shas) >= PR_COMMITS_CAP:   # the same commits the PR lists: what its head has that its base lacks
        shas = [c["sha"] for c in compare_commits(gh, repo, base, head)]
    if head not in shas:   # GitHub documents no order, so membership is all that can be asked
        raise Incomplete(f"the PR's head commit {head[:7]} is not in its commit listing, "
                         "which may be stale or cut short")
    pushers = pushers_by_commit(gh, repo, pr_event["head"]["ref"], base)
    bots = set(rules.app_logins(config).values())
    commits = []
    for sha in shas:
        files, author, committer = _commit_files(gh, repo, sha)
        commits.append(rules.Commit(sha, pushers.get(sha), files, made_by_app=bool({author, committer} & bots)))
    commits = tuple(commits)
    # The rules attribute each changed path through the commits that list it. A path no commit lists is
    # one the listings disagree about, so it cannot be attributed. A commit listing more than the PR
    # changes (a file a later commit reverts) is ordinary.
    listed = {name for commit in commits for name in commit.files}
    unlisted = [name for name in changed if name not in listed]
    if unlisted:
        shown = ", ".join(f"`{rules.printable(name)}`" for name in unlisted[:3])
        more = f" and {len(unlisted) - 3} more" if len(unlisted) > 3 else ""
        raise Incomplete(f"the PR changes {shown}{more}, which no commit's file list includes, "
                         "so the changes cannot be attributed to commits")
    reviews = tuple(rules.Review(r["user"]["login"], r["state"], r.get("commit_id") or "")
                    for r in gh.paginate(f"/repos/{repo}/pulls/{number}/reviews") if r.get("user"))
    return rules.PR(number, pr_event["head"]["sha"], head_repo != repo, changed, commits, reviews)


def bypass_note(gh, repo):
    try:
        suites = gh.paginate(f"/repos/{repo}/rulesets/rule-suites",
                             {"rule_suite_result": "bypass", "time_period": "month"})
    except GitHubError as err:
        return f"bypasses: listing unavailable to this token (HTTP {err.status})"
    if not suites:
        return "bypasses: none in the last month"
    return "bypasses in the last month: " + "; ".join(
        f"{s.get('actor_name')} on {s.get('ref')} at {s.get('pushed_at')}" for s in suites)


def _report(environ, text):
    print(text)
    if environ.get("GITHUB_STEP_SUMMARY"):
        with open(environ["GITHUB_STEP_SUMMARY"], "a") as handle:
            handle.write(text)


def error_command(finding):
    """The workflow command that puts a failed rule on the check run as an annotation titled `ownership`.

    It is how a reader (the sandbox probe included) tells the rules' verdict from a crash: a crashed
    check also ends red, but it never prints this. One line; `%` is the command syntax's escape character."""
    reason = " ".join(f"{finding.rule}: {finding.message}".split()).replace("%", "%25")
    return f"::error title=ownership::{reason}"


def main(environ=None, client=GitHub):
    """0 when the PR passes; 1 when the rules fail it or GitHub's listings cannot show all of it.
    Any other error is a crash and propagates: a crashed check is a red check. Only a rules failure prints
    an error annotation."""
    environ = os.environ if environ is None else environ
    with open(environ["GITHUB_EVENT_PATH"]) as handle:
        event = json.load(handle)
    repo = event["repository"]["full_name"]
    owner = event["repository"]["owner"]["login"]
    config = cfg.load(environ["TRUST_CONFIG"])
    gh = client(environ["GH_TOKEN"])
    try:
        pr = gather(gh, repo, event["pull_request"], config)
    except Incomplete as err:
        _report(environ, f"ownership: failed — {err}\n")
        return 1
    tags = [ref["ref"].removeprefix("refs/tags/") for ref in gh.paginate(f"/repos/{repo}/git/matching-refs/tags/")]
    problems, notes = verify.verify_rulesets(gh, repo, config)
    problems += verify.check_manifest(environ["TRUST_REPO_ROOT"])
    notes.append(bypass_note(gh, repo))
    findings = rules.evaluate(pr, config, tags, owner, problems)
    _report(environ, rules.summary(findings, pr) + "".join(f"\n- {note}" for note in notes) + "\n")
    if rules.passed(findings):
        return 0
    print(error_command(next(f for f in findings if f.fatal)))
    return 1


if __name__ == "__main__":
    sys.exit(main())
