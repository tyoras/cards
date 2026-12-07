// Creates (or updates) the GitLab release of the current tag, with release notes written by Claude Code.
// If Claude fails, the release notes fall back to the list of commits: the release is always created.
// Local check without GitLab: DRY_RUN=1 CI_COMMIT_TAG=<tag> node .gitlab/release/release.mjs
import { execFileSync, spawnSync } from 'node:child_process'
import { mkdirSync, readFileSync, rmSync, writeFileSync } from 'node:fs'

const env = process.env
const dryRun = env.DRY_RUN === '1'
const here = import.meta.dirname
const workDir = '.claude-release'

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
  if (!env[name]) throw new Error(`Missing variable ${name}`)
  return env[name]
}

// The model output is untrusted: it must not leak tokens, trigger quick actions or mention people
const sanitize = text => {
  let safe = text
  for (const name of ['CI_REPOSITORY_URL', 'CI_JOB_TOKEN', 'CLAUDE_CODE_OAUTH_TOKEN'])
    if (env[name]) safe = safe.replaceAll(env[name], '[redacted]')
  return safe
    .replace(/gitlab-ci-token:[^@\s]+@/g, 'gitlab-ci-token:[redacted]@')
    .replaceAll('<!--', '&lt;!--')
    .replace(/^(\s*)\//gm, '$1\\/')
    .replaceAll('@', '@​')
}

function previousTag(tag) {
  const result = spawnSync('git', ['describe', '--tags', '--abbrev=0', `${tag}^`], { encoding: 'utf8' })
  return result.status === 0 ? result.stdout.trim() : undefined
}

// Git's empty tree: the base of the diff for the first release
const emptyTree = '4b825dc642cb6eb9a060e54bf8d69288fbee4904'

function runClaude(range, previous, tag) {
  mkdirSync(workDir, { recursive: true })
  writeFileSync(`${workDir}/commits.txt`, git('log', '--no-merges', '--format=commit %h%n%B', range))
  writeFileSync(`${workDir}/diffstat.txt`, git('diff', '--stat=200', previous ?? emptyTree, tag))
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
        '--max-turns', '20',
        '--output-format', 'json'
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
    if (result.status !== 0 || output.is_error || !output.result?.trim())
      throw new Error(`Claude failed (${output.subtype}): ${output.result ?? result.stderr}`)
    return output.result.trim()
  } finally {
    rmSync(workDir, { recursive: true, force: true })
  }
}

const commitList = range =>
  git('log', '--no-merges', '--format=- %s', range).trim() || '- No changes'

function releaseNotes(tag, previous) {
  const range = previous ? `${previous}..${tag}` : tag
  let summary
  try {
    summary = runClaude(range, previous, tag)
  } catch (error) {
    console.error(`Falling back to the commit list: ${error.message}`)
    summary = commitList(range)
  }
  const sections = [
    summary,
    '### Docker images',
    `- CLI: \`tyoras/cards:${tag}\`\n- Server: \`tyoras/cards-server:${tag}\``
  ]
  if (previous && env.CI_PROJECT_URL)
    sections.push(`**Full changes**: [${previous}...${tag}](${env.CI_PROJECT_URL}/-/compare/${previous}...${tag})`)
  return sanitize(sections.join('\n\n'))
}

async function gitlab(method, path, body) {
  const response = await fetch(`${requireEnv('CI_API_V4_URL')}${path}`, {
    method,
    headers: { 'JOB-TOKEN': requireEnv('CI_JOB_TOKEN'), 'Content-Type': 'application/json' },
    body: body && JSON.stringify(body)
  })
  return response
}

async function publish(tag, description) {
  const project = `/projects/${requireEnv('CI_PROJECT_ID')}/releases`
  const release = { tag_name: tag, name: tag, description }
  let response = await gitlab('POST', project, release)
  // The release already exists when the job is retried: update its notes
  if (response.status === 409)
    response = await gitlab('PUT', `${project}/${encodeURIComponent(tag)}`, { name: tag, description })
  if (!response.ok) throw new Error(`Release ${tag}: ${response.status} ${await response.text()}`)
  console.log(`Release ${tag} published: ${(await response.json())._links?.self ?? ''}`)
}

async function main() {
  const tag = requireEnv('CI_COMMIT_TAG')
  const previous = previousTag(tag)
  const description = releaseNotes(tag, previous)
  if (dryRun) console.log(description)
  else await publish(tag, description)
}

main().catch(error => {
  console.error(error)
  process.exit(1)
})
