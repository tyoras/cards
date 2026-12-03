// Reviews a merge request with Claude Code, then posts inline comments and a summary note.
// Claude only reads files and returns JSON: this script is the only part talking to GitLab.
// Local check without GitLab: DRY_RUN=1 BASE_SHA=<commit> node .gitlab/claude-review/review.mjs
import { execFileSync, spawnSync } from 'node:child_process'
import { mkdirSync, readFileSync, rmSync, writeFileSync } from 'node:fs'
import { setTimeout as sleep } from 'node:timers/promises'

const env = process.env
const dryRun = env.DRY_RUN === '1'
const here = import.meta.dirname
const workDir = '.claude-review'
const marker = /^<!-- claude-review sha=([0-9a-f]{40}) -->/

// Places holding credentials: process environments, git config (clone URL with the job token),
// the runner's temporary directory next to the checkout, and Claude's own configuration
const deniedReads = [
  'Read(//proc/**)',
  'Read(.git/**)',
  `Read(/${process.cwd()}.tmp/**)`,
  'Read(~/.claude/**)',
  'Read(~/.claude.json)'
]

const git = (...args) =>
  execFileSync('git', ['-c', 'core.quotePath=false', ...args], { encoding: 'utf8', maxBuffer: 256 * 1024 * 1024 })

const requireEnv = name => {
  if (!env[name]) throw new Error(`Missing variable ${name} (if it is defined in GitLab, check that it is not "protected")`)
  return env[name]
}

async function gitlab(method, path, body) {
  const response = await fetch(`${env.CI_API_V4_URL}${path}`, {
    method,
    headers: { 'PRIVATE-TOKEN': env.CLAUDE_REVIEW_GITLAB_TOKEN, 'Content-Type': 'application/json' },
    body: body && JSON.stringify(body)
  })
  if (!response.ok) throw new Error(`${method} ${path}: ${response.status} ${await response.text()}`)
  return response.json()
}

// The model output is untrusted: it must not trigger quick actions (/merge, /approve...), mentions or fake markers
const sanitize = text => {
  let safe = text
  for (const name of ['CI_REPOSITORY_URL', 'CI_JOB_TOKEN', 'CLAUDE_CODE_OAUTH_TOKEN', 'CLAUDE_REVIEW_GITLAB_TOKEN'])
    if (env[name]) safe = safe.replaceAll(env[name], '[redacted]')
  return safe
    .replace(/gitlab-ci-token:[^@\s]+@/g, 'gitlab-ci-token:[redacted]@')
    .replaceAll('<!--', '&lt;!--')
    .replace(/^(\s*)\//gm, '$1\\/')
    .replaceAll('@', '@​')
}

// Map of new path -> { oldPath, added lines }
function addedLines(base, head) {
  const files = new Map()
  let oldPath, current
  let skip = 0
  for (const line of git('diff', '--no-ext-diff', '--no-color', '--find-renames', '-U0', base, head).split('\n')) {
    if (line.startsWith('\\')) continue
    if (skip > 0) {
      skip--
      continue
    }
    const hunk = /^@@ -\d+(?:,(\d+))? \+(\d+)(?:,(\d+))? @@/.exec(line)
    if (hunk) {
      const removed = Number(hunk[1] ?? 1)
      const start = Number(hunk[2])
      const added = Number(hunk[3] ?? 1)
      for (let i = 0; i < added; i++) current?.lines.add(start + i)
      skip = removed + added
    } else if (line.startsWith('--- ')) {
      oldPath = line.startsWith('--- a/') ? line.slice(6).replace(/\t$/, '') : undefined
    } else if (line.startsWith('+++ ')) {
      current = undefined
      if (line.startsWith('+++ b/')) {
        const newPath = line.slice(6).replace(/\t$/, '')
        current = { oldPath: oldPath ?? newPath, lines: new Set() }
        files.set(newPath, current)
      }
    }
  }
  return files
}

function runClaude(diff) {
  mkdirSync(workDir, { recursive: true })
  writeFileSync(`${workDir}/diff.patch`, diff)
  // Only what Claude needs: no GitLab token, no other CI variable
  const childEnv = Object.fromEntries(
    ['PATH', 'HOME', 'USER', 'LANG', 'TMPDIR', 'CLAUDE_CODE_OAUTH_TOKEN'].filter(k => env[k]).map(k => [k, env[k]])
  )
  try {
    const result = spawnSync(
      'claude',
      [
        '-p',
        '--permission-mode', 'dontAsk',
        '--tools', 'Read,Grep,Glob',
        '--allowedTools', 'Read,Grep,Glob',
        '--disallowedTools', ...deniedReads,
        // No --mcp-config: ignores the MCP servers configured on the machine or in the repository
        '--strict-mcp-config',
        '--max-turns', '40',
        '--output-format', 'json',
        '--json-schema', readFileSync(`${here}/schema.json`, 'utf8')
      ],
      { input: readFileSync(`${here}/prompt.md`, 'utf8'), env: childEnv, encoding: 'utf8', maxBuffer: 64 * 1024 * 1024 }
    )
    if (result.error) throw result.error
    let output
    try {
      output = JSON.parse(result.stdout)
    } catch {
      throw new Error(`Claude exited with ${result.status}: ${result.stderr || result.stdout}`)
    }
    if (result.status !== 0 || output.is_error || !output.structured_output)
      throw new Error(`Claude review failed (${output.subtype}): ${output.result ?? result.stderr}`)
    return output.structured_output
  } finally {
    rmSync(workDir, { recursive: true, force: true })
  }
}

const isAncestor = (sha, head) => spawnSync('git', ['merge-base', '--is-ancestor', sha, head]).status === 0

async function loadMergeRequest() {
  if (dryRun) {
    const head = git('rev-parse', 'HEAD').trim()
    const base = git('rev-parse', env.BASE_SHA ?? 'HEAD~1').trim()
    return { refs: { base_sha: base, start_sha: base, head_sha: head } }
  }
  requireEnv('CLAUDE_CODE_OAUTH_TOKEN')
  requireEnv('CLAUDE_REVIEW_GITLAB_TOKEN')
  const path = `/projects/${requireEnv('CI_MERGE_REQUEST_PROJECT_ID')}/merge_requests/${requireEnv('CI_MERGE_REQUEST_IID')}`
  const head = env.CI_MERGE_REQUEST_SOURCE_BRANCH_SHA || requireEnv('CI_COMMIT_SHA')

  // GitLab refreshes diff_refs asynchronously after a push
  let refs
  for (let attempt = 0; attempt < 5; attempt++) {
    if (attempt > 0) await sleep(3000)
    refs = (await gitlab('GET', path)).diff_refs
    if (refs?.head_sha === head) break
  }
  if (refs?.head_sha !== head) return { path, refs: undefined }

  const me = await gitlab('GET', '/user')
  let summaryNote
  for (let page = 1; !summaryNote; page++) {
    const notes = await gitlab('GET', `${path}/notes?per_page=100&page=${page}`)
    summaryNote = notes.find(note => note.author.id === me.id && marker.test(note.body))
    if (notes.length < 100) break
  }
  return { path, refs, summaryNote }
}

async function main() {
  const { path, refs, summaryNote } = await loadMergeRequest()
  if (!refs) return console.log('The merge request has a newer commit, skipping this one')
  const { base_sha: base, head_sha: head } = refs

  const lastReviewed = summaryNote && marker.exec(summaryNote.body)[1]
  if (lastReviewed === head) return console.log(`${head} is already reviewed`)
  const incremental = Boolean(lastReviewed) && isAncestor(lastReviewed, head)
  const from = incremental ? lastReviewed : base

  // Restricting to the files of the merge request hides most of what a merge of the target branch brings in
  const paths = git('diff', '--name-only', '-z', base, head).split('\0').filter(Boolean)
  const diff = paths.length ? git('--literal-pathspecs', 'diff', '--no-ext-diff', '--no-color', from, head, '--', ...paths) : ''
  if (!diff.trim()) return console.log('Nothing to review')

  console.log(`Reviewing ${from}..${head}`)
  const { summary, findings } = runClaude(diff)

  const commentable = addedLines(base, head)
  const notInline = []
  let inlineCount = 0
  for (const finding of findings) {
    const body = `**${finding.severity}: ${sanitize(finding.title)}**\n\n${sanitize(finding.body)}`
    const file = commentable.get(finding.file)
    if (!file?.lines.has(finding.line)) {
      notInline.push({ finding, body })
      continue
    }
    const discussion = {
      body,
      position: { position_type: 'text', ...refs, old_path: file.oldPath, new_path: finding.file, new_line: finding.line }
    }
    if (dryRun) {
      console.log(JSON.stringify(discussion, null, 2))
      inlineCount++
      continue
    }
    try {
      await gitlab('POST', `${path}/discussions`, discussion)
      inlineCount++
    } catch (error) {
      console.warn(`Inline comment rejected, moved to the summary: ${error.message}`)
      notInline.push({ finding, body })
    }
  }

  const section = [
    `### Claude review of ${head.slice(0, 8)}${incremental ? ` (changes since ${from.slice(0, 8)})` : ''}`,
    sanitize(summary),
    `${findings.length} finding(s), ${inlineCount} posted inline.`,
    ...notInline.map(({ finding, body }) => `\`${sanitize(finding.file).replaceAll('`', '')}:${finding.line}\`\n\n${body}`)
  ].join('\n\n')
  const previous = summaryNote ? `\n\n---\n\n${summaryNote.body.replace(marker, '').trim()}` : ''
  const note = { body: `<!-- claude-review sha=${head} -->\n${section}${previous}` }

  // Last step on purpose: the commit only counts as reviewed once everything is posted
  if (dryRun) console.log(note.body)
  else if (summaryNote) await gitlab('PUT', `${path}/notes/${summaryNote.id}`, note)
  else await gitlab('POST', `${path}/notes`, note)
}

main().catch(error => {
  console.error(error.message)
  process.exitCode = 1
})
