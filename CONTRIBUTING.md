- format code using `sbt scalafmt`
- format test using `sbt test:scalafmt`
- format sbt using `sbt sbt:scalafmt`

## Automated merge request review

Each push to a non-draft merge request runs the `claude_review` job, which posts inline comments and a summary note.
Merge requests from forks and from Scala Steward are skipped. After marking a draft as ready, use "Run pipeline" on the
merge request or push again. The job never blocks a merge.

Required CI/CD variables, **masked** and **not protected** (merge request branches cannot read protected variables):

- `CLAUDE_CODE_OAUTH_TOKEN`: output of `claude setup-token`
- `CLAUDE_REVIEW_GITLAB_TOKEN`: GitLab token with the `api` scope, used to post the comments

The review instructions are in `.gitlab/claude-review/prompt.md`. To try them locally on the last commit, without posting:
`DRY_RUN=1 BASE_SHA=HEAD~1 node .gitlab/claude-review/review.mjs`

## Releasing

Run `scripts/release.sh` from an up to date `master`. It lists the commits since the last tag, proposes the next
version (the `tlBaseVersion` of `build.sbt` when it is ahead of the last tag, else the next patch), lets you edit it,
then creates and pushes the annotated tag.

The tag pipeline builds and pushes the Docker images, then the `release` job creates the GitLab release with notes
written by Claude Code from the commits (the plain commit list if Claude fails). It uses the job token and the
`CLAUDE_CODE_OAUTH_TOKEN` variable above.

Tags must be protected (Settings > Repository > Protected tags, pattern `*`): pipelines only run for protected tags.

The release notes instructions are in `.gitlab/release/prompt.md`. To try them locally, without publishing:
`DRY_RUN=1 CI_COMMIT_TAG=0.3.0 node .gitlab/release/release.mjs`
