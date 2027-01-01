#!/usr/bin/env bun
// btrfs snapshot backups. to set up a disk, see the dotfiles readme.
//
//   backup.ts [--no-detach]  back up and detach the disk.
//   backup.ts diff           list what changed since the last backup. slow.
//   backup.ts prune          delete old backups. asks first.
//   backup.ts scrub          check every backup for damage. slow.
//
// eg, back up then check it:
//
//   backup.ts --no-detach && time backup.ts diff &> ~/desk/diff.text
//
//   backup=/media/user/pack/archive/archive-2026-12-31-17-05
//   time for dir in /home/user /etc /usr; do
//     diff --recursive --brief --no-dereference --exclude=node_modules "$backup$dir" "$dir"
//   done &> ~/desk/diff.text
import {
  appendFileSync,
  existsSync,
  readdirSync,
  readFileSync,
  readSync
} from 'node:fs'
import {homedir} from 'node:os'
import {createInterface} from 'node:readline'
import {Readable} from 'node:stream'
import {styleText} from 'node:util'
import {$} from 'bun'

const home: string = homedir()
const srcs: readonly string[] = [home, '/etc', '/usr']
/** update when changing disks. it must be on btrfs. */
const outDir: string = '/media/user/pack/archive'
/** optional, and private, so it isn't in dotfiles. */
const excludesPath: string = `${home}/bin/backup-excludes.rsync`
/** what to copy, shared so that `diff()` skips what `backup()` does. */
const rsyncArgs: readonly string[] = [
  '--archive',
  '--acls',
  '--xattrs',
  '--relative', // keep full paths: `/home/user`, not `/user`.
  // without this, no later run could open the copy of a folder that can't be
  // read, to delete it.
  '--chmod=Du+rx',
  // only changes `archive-next`. stops at the first folder that can't be read.
  '--delete',
  ...(existsSync(excludesPath) ? [`--exclude-from=${excludesPath}`] : [])
]

/** saved locally for easy inspection, and backed up with everything else. */
const diagnosticsDir: string = `${home}/tmp/system-diagnostics`
// to-do: support NVM and versioned tools.
// to-do: witr or htop sorted by CPU usage.
const diagnostics: {readonly [name: string]: readonly string[]} = {
  // first, before anything on screen changes. writes its own file.
  screenshot: ['gnome-screenshot', `--file=${diagnosticsDir}/screenshot.png`],
  dpkg: ['dpkg', '--list'],
  code: ['code', '--list-extensions'],
  npm: ['npm', '-g', 'ls', '--depth=0'],
  pip: ['pip', 'freeze'],
  gem: ['gem', 'list', '-a'],
  go: ['go', 'list', '...'],
  top: ['top', '-bn1', '-w512'],
  xwininfo: ['xwininfo', '-tree', '-root', '-all'],
  sensors: ['sensors'],
  lshw: ['lshw', '-numeric'],
  lspci: ['lspci', '-vv'],
  lsusb: ['lsusb', '--tree', '-vv'],
  flatpak: ['flatpak', 'list', '--all', '--columns=all']
}
const requiredDiagnostics: readonly string[] = ['screenshot', 'dpkg', 'code']

/** ends the name of a backup that was kept despite problems. */
const bad: string = '-bad'
/** eg, `archive-2026-12-31-07-00` or `archive-2026-12-31-07-00-bad`. */
const nameRegex: RegExp = /^archive-\d{4}-\d{2}-\d{2}-\d{2}-\d{2}(?:-bad)?$/
const dateStart: number = 'archive-'.length

/** puts rsync's `%o %n` lines in plain words. */
export function formatDiff(out: string): string {
  return out.replace(/^del\. /gm, 'deleted /').replace(/^send /gm, 'changed ')
}

/** eg, `archive-2026-12-31-07-00`, in local time. */
export function formatName(date: Readonly<Date>): string {
  // Swedish dates are ISO 8601 with a space: `2026-12-31 07:00:00`.
  return `archive-${date.toLocaleString('sv').slice(0, 16).replace(/[ :]/g, '-')}`
}

/**
 * returns the backups to delete. keeps the newest of each of the last 30 days,
 * the last 24 months, and every year: about 60 in all. counts only days and
 * months that have a backup, so time away from the disk never costs old ones.
 * a complete backup is kept over a newer bad one.
 */
export function findOld(names: readonly string[]): string[] {
  const newestFirst = names.toSorted().reverse()
  const keep = new Set([
    ...newestPer('YYYY-MM-DD', newestFirst).slice(0, 30),
    ...newestPer('YYYY-MM', newestFirst).slice(0, 24),
    ...newestPer('YYYY', newestFirst)
  ])
  return names.filter(name => !keep.has(name))
}

/**
 * returns the newest complete backup of each day, month, or year, newest first,
 * or the newest bad one if that's all there is.
 */
export function newestPer(
  period: 'YYYY-MM-DD' | 'YYYY-MM' | 'YYYY',
  newestFirst: readonly string[]
): string[] {
  const groups = Map.groupBy(newestFirst, name =>
    name.slice(0, dateStart + period.length)
  )
  return [...groups.values()].map(
    group => group.find(name => !name.endsWith(bad)) ?? group[0]!
  )
}

/** lists every backup as keep or delete, with deletes in bold. */
export function formatReport(
  names: readonly string[],
  old: readonly string[]
): string {
  return names
    .map(name => {
      const [year, month, day, hour, min] = name.slice(dateStart).split('-')
      const time = `${year}-${month}-${day} ${hour}:${min}${name.endsWith(bad) ? ' bad' : ''}`
      return old.includes(name)
        ? styleText('bold', `${time} delete`)
        : `${time} keep`
    })
    .join('\n')
}

/**
 * says how the copy went, by rsync's exit code, or returns undefined if it's
 * too broken to keep.
 */
export function formatResult(exitCode: number | null): string | undefined {
  if (exitCode === 0) return 'the backup is complete.'
  // usual for a home in use.
  if (exitCode === 24)
    return 'the backup is complete, except for the files above, which vanished during the copy.'
  // often a file only root can read, but a failing disk ends the same way.
  if (exitCode === 23)
    return 'the backup has problems. the files above may be missing, old, or damaged in it, and some deleted files may still be there.'
  return
}

/**
 * asks until the answer is yes or no, since an enter typed during a long copy
 * isn't one. returns false if input ends.
 */
function ask(question: string): boolean {
  for (;;) {
    const answer = readLine(`${question} [y/n]`)
    if (answer == null || /^no?$/i.test(answer)) return false
    if (/^y(?:es)?$/i.test(answer)) return true
  }
}

/**
 * copies `srcs` to `archive-next` in `outDir`, then takes a read-only snapshot
 * of it as the new backup, and detaches the disk if asked. never changes an
 * earlier backup. throws if anything looks wrong, and running it again picks up
 * where `archive-next` left off.
 */
async function backup(after: 'Detach' | 'NoDetach'): Promise<void> {
  for (const src of srcs)
    if (!existsSync(src)) throw Error(`source ${src} doesn't exist`)

  const disk = await findDisk()
  checkDisk(disk.uuid)

  // held until this process ends. otherwise, the first of two runs to finish
  // would take the other's half-copied files for a complete backup.
  try {
    Bun.listen({unix: `\0${outDir}`, socket: {data() {}}}).unref()
  } catch (err) {
    throw Error('another backup is running.', {cause: err})
  }

  // names are in local time, so they can go backwards. the newest has to sort
  // last, or `prune()` could delete it.
  const name = formatName(new Date())
  const last = listNames().at(-1)
  if (last && last >= name)
    throw Error(
      `the last backup, ${last}, isn't older than ${name}. check the clock and time zone, or try again later.`
    )

  const excluding = existsSync(excludesPath)
    ? `what's in ${excludesPath}`
    : `nothing (no ${excludesPath})`
  const start = readLine(
    `back up ${srcs.join(', ')} to ${outDir}/${name}, excluding ${excluding}? takes a screenshot right away. enter to start, or ctrl-c to abort.`
  )
  if (start == null || !/^(?:y|yes)?$/i.test(start))
    throw Error('nothing was backed up.')

  const startMillis = performance.now()
  await saveDiagnostics()

  // shares every file with the last backup, so only changes are written.
  const next = `${outDir}/archive-next`
  if (!existsSync(next))
    if (last) await $`btrfs subvolume snapshot ${outDir}/${last} ${next}`
    else await $`btrfs subvolume create ${next}`

  const errorsPath = `${diagnosticsDir}/rsync.text`
  await Bun.write(errorsPath, '')

  // these aren't copied:
  // - owners, and groups you aren't in, which only root can set.
  // - hard links (`--hard-links`), which become separate files. with
  //   `--inplace`, replacing one of two linked files would silently put its
  //   contents in both.
  // - extended attributes that only root can write, such as a program's
  //   capabilities. rsync skips them without saying so.
  // - creation dates, which Linux can't set.
  const rsync = Bun.spawn(
    [
      'rsync',
      ...rsyncArgs,
      // `diff()` leaves this out, or it'd call an excluded file deleted.
      '--delete-excluded',
      '--info=progress2', // its last line has how long it took.
      '--stats', // a surprising count is the first sign of a missing folder.
      // write only the changed parts of a file, so the rest stays shared.
      '--inplace',
      '--no-whole-file',
      // compare times to the nanosecond. by default, rsync misses a file changed
      // within a second of its last backup if its size is the same.
      '--modify-window=-1',
      // finish writing each file before setting its time. otherwise, after a power
      // loss, the next run could take an unwritten file for a finished one.
      '--fsync',
      ...srcs,
      next
    ],
    {stdio: ['inherit', 'inherit', 'pipe']}
  )
  // show and save errors as they happen, since a copy can take hours and ctrl-c
  // shouldn't lose them.
  for await (const bin of rsync.stderr) {
    process.stderr.write(bin)
    appendFileSync(errorsPath, bin)
  }
  await rsync.exited
  const errors = readFileSync(errorsPath)
  // again, together, since hours of progress may have scrolled past.
  process.stderr.write(errors)
  await $`sync --file-system ${next}`
  checkDisk(disk.uuid)

  const result = formatResult(rsync.exitCode)
  const done = `${outDir}/${name}${rsync.exitCode === 23 ? bad : ''}`
  if (
    !result ||
    (rsync.exitCode === 23 &&
      !ask(`\n${result} see ${errorsPath}. keep it as ${done}?`))
  )
    throw Error(
      `no backup made (rsync ${rsync.signalCode ?? `exit ${rsync.exitCode}`}). run \`backup.ts\` again to pick up where it left off.`
    )
  // rsync copied this file while still writing to it.
  await Bun.write(`${next}${errorsPath}`, errors)
  // named only once it's complete, and read-only, so nothing changes it by
  // accident.
  await $`btrfs subvolume snapshot -r ${next} ${done}`
  // kept, but not a success, so `backup.ts && …` stops.
  if (rsync.exitCode === 23) process.exitCode = 1

  await $`df --human-readable ${outDir}`
  // hours, minutes, and seconds. starts over after a day.
  const took = new Date(performance.now() - startMillis)
    .toISOString()
    .slice(11, 19)
  console.log(`\n${result} it took ${took}.\n`)
  if (after === 'NoDetach') return
  try {
    await detach(disk.path)
  } catch (err) {
    throw Error(
      "the backup is kept, but the disk isn't safe to unplug. close whatever is using it, then eject it in Files.",
      {cause: err}
    )
  }
  console.log('safe to unplug.')
}

/**
 * throws if btrfs has ever seen a read, write, or checksum error on the disk.
 * any may mean that it's failing.
 */
function checkDisk(uuid: string): void {
  const errors = readFileSync(
    `/sys/fs/btrfs/${uuid}/devinfo/1/error_stats`,
    'utf8'
  ).trim()
  if (errors.split('\n').some(ln => !ln.endsWith(' 0')))
    throw Error(
      `the disk has had errors; back up to another, then see \`btrfs device stats\`:\n${errors}`
    )
}

/** unmounts, locks, and powers off an unlocked disk. doesn't need sudo. */
async function detach(disk: string): Promise<void> {
  // lists the unlocked disk, then the encrypted one under it. only the latter can
  // be powered off.
  const disks =
    await $`lsblk --inverse --list --noheadings --paths --output=NAME ${disk}`.text()
  const luks = disks.split('\n')[1]
  if (!luks) throw Error(`no encrypted disk under ${disk}`)
  await $`udisksctl unmount --block-device=${disk}`
  await $`udisksctl lock --block-device=${luks}`
  await $`udisksctl power-off --block-device=${luks}`
}

/**
 * lists files whose contents changed since the newest backup. reads every file
 * on both sides instead of trusting sizes and times, so it takes hours. changes
 * nothing. rsync lists a file that it can't read as changed, without an error.
 */
async function diff(): Promise<void> {
  const last = listNames().at(-1)
  if (!last) throw Error(`no backups in ${outDir}`)
  const disk = await findDisk()
  const rsync = Bun.spawn(
    [
      'rsync',
      ...rsyncArgs,
      '--dry-run',
      '--checksum',
      '--omit-dir-times',
      '--out-format=%o %n',
      ...srcs,
      `${outDir}/${last}`
    ],
    {stdio: ['inherit', 'pipe', 'inherit']}
  )
  const lns = createInterface({input: Readable.fromWeb(rsync.stdout)})
  for await (const ln of lns) console.log(formatDiff(ln))
  await rsync.exited
  // the list doesn't tell a damaged file from a changed one.
  checkDisk(disk.uuid)
  // 24 only means that files vanished while comparing.
  if (rsync.exitCode !== 0 && rsync.exitCode !== 24)
    throw Error(
      `some files couldn't be compared (rsync ${rsync.signalCode ?? `exit ${rsync.exitCode}`}); see the errors above`
    )
}

/** returns the unlocked disk that `outDir` is on. throws if it isn't btrfs. */
async function findDisk(): Promise<{path: string; uuid: string}> {
  const mount =
    await $`findmnt --noheadings --nofsroot --output=FSTYPE,UUID,SOURCE --target=${outDir}`.text()
  const [fs, uuid, path] = mount.trim().split(/\s+/)
  if (fs !== 'btrfs') throw Error(`${outDir} is on ${fs}, not btrfs`)
  return {path: path!, uuid: uuid!}
}

/** finished backups, so not `archive-next`, oldest first. */
function listNames(): string[] {
  return readdirSync(outDir)
    .filter(name => nameRegex.test(name))
    .sort()
}

/** prints an error and its causes, deepest first, so the last line says most. */
function printError(err: unknown): void {
  if (err instanceof Error && err.cause) printError(err.cause)
  // a failed command's message doesn't say which, so show where it was.
  console.error(
    err instanceof Error && !(err instanceof $.ShellError) ? err.message : err
  )
}

/**
 * permanently deletes the backups that `findOld()` returns, after listing them
 * and asking. needs sudo.
 */
function prune(): void {
  const names = listNames()
  const old = findOld(names)
  console.log(`${formatReport(names, old)}\n`)
  if (!old.length) {
    console.log('nothing to delete.')
    return
  }
  if (!ask(`delete ${old.length} of ${names.length} backups permanently?`))
    return
  sudo([
    'btrfs',
    'subvolume',
    'delete',
    ...old.map(name => `${outDir}/${name}`)
  ])
  // btrfs frees the space in the background, even if this wait is stopped.
  console.log('\nfreeing the space. ctrl-c is safe.')
  console.time('freed the space')
  sudo(['btrfs', 'subvolume', 'sync', outDir])
  console.timeEnd('freed the space')
}

/**
 * shows `msg` and returns what's typed up to enter, or undefined if input ends
 * first, eg, by ctrl-d. `prompt()` returns null for both.
 */
function readLine(msg: string): string | undefined {
  process.stdout.write(`${msg} `)
  const char = Buffer.alloc(1)
  let ln = ''
  while (readSync(0, char)) {
    if (char[0] === 0x0a) return ln.trim()
    ln += char.toString('latin1')
  }
  return
}

/**
 * saves a screenshot and what's installed, running, and plugged in to
 * `diagnosticsDir`, so they're part of the backup. throws only if one of
 * `requiredDiagnostics` fails.
 */
async function saveDiagnostics(): Promise<void> {
  await $`mkdir --parents ${diagnosticsDir}`
  const failed = []
  for (const [name, cmd] of Object.entries(diagnostics)) {
    const {exitCode, stdout, stderr} = await $`${cmd}`.nothrow().quiet()
    const out = `${stdout.toString()}${stderr.toString()}`
    await Bun.write(`${diagnosticsDir}/${name}.text`, out)
    if (exitCode) failed.push(name)
    if (exitCode && requiredDiagnostics.includes(name))
      throw Error(`\`${cmd.join(' ')}\` failed: ${out}`)
  }
  if (failed.length)
    console.log(`these diagnostics failed: ${failed.join(', ')}.`)
}

/**
 * rereads everything on the disk and checks it against btrfs's checksums. file
 * damage is only reported, since there's one copy of each. throws if there's
 * any.
 */
function scrub(): void {
  console.log('checking every backup. ctrl-c is safe.')
  console.time('checked')
  sudo(['btrfs', 'scrub', 'start', '-B', outDir]) // `-B` waits for it.
  console.timeEnd('checked')
}

/**
 * runs a command as root on the terminal itself. through a pipe, as `$` does,
 * sudo garbles the line breaks.
 */
function sudo(cmd: readonly string[]): void {
  const {exitCode, signalCode} = Bun.spawnSync(['sudo', ...cmd], {
    stdio: ['inherit', 'inherit', 'inherit']
  })
  // sudo gives the command its own terminal, so ctrl-c doesn't end this too.
  if (signalCode === 'SIGINT') process.exit(130)
  if (exitCode !== 0) throw Error(`\`sudo ${cmd.join(' ')}\` failed`)
}

if (import.meta.main) {
  const cmd = process.argv.slice(2).join(' ')
  try {
    if (!existsSync(outDir)) throw Error(`destination ${outDir} doesn't exist`)
    if (cmd === '') await backup('Detach')
    else if (cmd === '--no-detach') await backup('NoDetach')
    else if (cmd === 'diff') await diff()
    else if (cmd === 'prune') prune()
    else if (cmd === 'scrub') scrub()
    else
      throw Error(
        `unknown command "${cmd}"; run \`backup.ts\`, \`backup.ts --no-detach\`, \`backup.ts diff\`, \`backup.ts prune\`, or \`backup.ts scrub\``
      )
  } catch (err) {
    printError(err)
    process.exitCode = 1
  }
}
