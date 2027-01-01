import {expect, test} from 'bun:test'
import {
  chmodSync,
  existsSync,
  linkSync,
  mkdirSync,
  mkdtempSync,
  readdirSync,
  readFileSync,
  renameSync,
  rmSync,
  statSync,
  symlinkSync,
  utimesSync,
  writeFileSync
} from 'node:fs'
import {tmpdir} from 'node:os'
import {dirname, join} from 'node:path'
import {styleText} from 'node:util'
import {
  findOld,
  formatDiff,
  formatName,
  formatReport,
  formatResult,
  newestPer
} from './backup.ts'

type Run = {code: number | null; out: string}

type ExitRow = {
  name: string
  args?: string[]
  keys?: string
  setup: (box: Box) => unknown
  /** null if a signal stopped it. */
  want: number | null
  /** how many are left, or undefined if the disk is gone. */
  backups: number | undefined
}

/**
 * a throwaway home and backup disk. runs a copy of `backup.ts` pointed at them,
 * with the real rsync and stand-ins for everything that touches a real disk.
 */
class Box {
  readonly #dir: string = mkdtempSync(join(tmpdir(), 'backup-test-'))

  constructor() {
    for (const dir of ['bin', 'home/bin', 'disk', 'sys/id/devinfo/1'])
      mkdirSync(join(this.#dir, dir), {recursive: true})
    // no other program can be found, so a test can't reach the real sudo.
    for (const cmd of ['cp', 'df', 'rm', 'rsync'])
      symlinkSync(`/usr/bin/${cmd}`, join(this.#dir, 'bin', cmd))
    for (const cmd of ['code', 'dpkg', 'gnome-screenshot', 'sync', 'udisksctl'])
      this.fake(cmd, '')
    this.fake('sudo', '"$@"')
    this.fake('findmnt', 'echo "btrfs id /dev/mapper/open"')
    this.fake(
      'lsblk',
      `echo /dev/mapper/open
      [[ $* != *--inverse* ]] || printf '/dev/locked\\n/dev/whole\\n'`
    )
    this.fake(
      'btrfs',
      `case "$2 $3" in
        'snapshot -r') cp --archive "$4" "$5" ;;
        snapshot*) cp --archive "$3" "$4" ;;
        create*) /usr/bin/mkdir "$3" ;;
        delete*) shift 2; rm --recursive "$@" ;;
      esac`
    )
    this.diskErrors(0)
    this.write('bin/backup-excludes.rsync', 'node_modules/\n')

    let src = readFileSync(join(import.meta.dir, 'backup.ts'), 'utf8')
    for (const [from, to] of [
      ["[home, '/etc', '/usr']", '[home]'],
      ["'/media/user/pack/archive'", `'${this.#dir}/disk'`],
      ['/sys/fs/btrfs/', `${this.#dir}/sys/`]
    ] as const) {
      if (src.split(from).length !== 2) {
        this[Symbol.dispose]()
        throw Error(`no single ${from}`)
      }
      src = src.replace(from, () => to)
    }
    writeFileSync(join(this.#dir, 'backup.ts'), src)
  }

  [Symbol.dispose](): void {
    rmSync(this.#dir, {recursive: true})
  }

  /** dated backups, oldest first. */
  get backups(): string[] {
    return readdirSync(this.disk(''))
      .filter(name => name !== 'archive-next')
      .sort()
  }

  /** the stand-ins that ran, in order, with their arguments. */
  get calls(): string[] {
    const path = join(this.#dir, 'calls')
    if (!existsSync(path)) return []
    return readFileSync(path, 'utf8').trim().split('\n')
  }

  /** where btrfs would count the disk's errors. */
  get errorsPath(): string {
    return join(this.#dir, 'sys/id/devinfo/1/error_stats')
  }

  /** renames the only backup from today, since names only go to the minute. */
  age(name: string): void {
    renameSync(this.disk(this.backups.at(-1)!), this.disk(name))
  }

  /** a path on the backup disk. */
  disk(path: string): string {
    return join(this.#dir, 'disk', path)
  }

  diskErrors(count: number): void {
    writeFileSync(this.errorsPath, `write_errs ${count}\nread_errs 0\n`)
  }

  fake(cmd: string, script: string): void {
    const path = join(this.#dir, 'bin', cmd)
    rmSync(path, {force: true})
    writeFileSync(
      path,
      `#!/bin/bash\necho "${cmd} $*" >> '${this.#dir}/calls'\n${script}\n`,
      {mode: 0o755}
    )
  }

  /** a stand-in's path. */
  bin(cmd: string): string {
    return join(this.#dir, 'bin', cmd)
  }

  /** a path in home. */
  home(path: string): string {
    return join(this.#dir, 'home', path)
  }

  /** a home file's text in a backup, or undefined if it isn't there. */
  read(name: string, path: string): string | undefined {
    const file = join(this.disk(name), this.home(path))
    return existsSync(file) ? readFileSync(file, 'utf8') : undefined
  }

  /** runs `backup.ts`, typing `keys`. */
  run(args: readonly string[] = [], keys: string = '\n'): Run {
    const {exitCode, stdout, stderr} = Bun.spawnSync(
      [process.execPath, join(this.#dir, 'backup.ts'), ...args],
      {
        // `bun test` runs in UTC.
        env: {HOME: this.home(''), PATH: join(this.#dir, 'bin'), TZ: 'UTC'},
        stdin: Buffer.from(keys)
      }
    )
    return {code: exitCode, out: `${stdout.toString()}${stderr.toString()}`}
  }

  write(path: string, text: string): void {
    mkdirSync(dirname(this.home(path)), {recursive: true})
    writeFileSync(this.home(path), text)
  }
}

test('name is in local time, padded', () => {
  // `bun test` runs in UTC, where this couldn't fail.
  process.env.TZ = 'America/Denver'
  const name = formatName(new Date('2027-01-02T10:04:59Z'))
  process.env.TZ = 'UTC'
  expect(name).toBe('archive-2027-01-02-03-04')
})

for (const row of [
  {
    period: 'YYYY-MM-DD',
    want: [
      'archive-2027-01-01-00-00',
      'archive-2026-12-31-23-59',
      'archive-2026-12-01-07-00',
      'archive-2026-01-31-07-00',
      'archive-2025-12-31-07-00'
    ]
  },
  {
    period: 'YYYY-MM',
    want: [
      'archive-2027-01-01-00-00',
      'archive-2026-12-31-23-59',
      'archive-2026-01-31-07-00',
      'archive-2025-12-31-07-00'
    ]
  },
  {
    period: 'YYYY',
    want: [
      'archive-2027-01-01-00-00',
      'archive-2026-12-31-23-59',
      'archive-2025-12-31-07-00'
    ]
  }
] as const)
  test(`newest per ${row.period}`, () => {
    const newestFirst = [
      'archive-2027-01-01-00-00',
      'archive-2026-12-31-23-59',
      'archive-2026-12-31-07-00',
      'archive-2026-12-01-07-00',
      'archive-2026-01-31-07-00',
      'archive-2025-12-31-07-00'
    ]
    expect(newestPer(row.period, newestFirst)).toStrictEqual([...row.want])
    expect(newestPer(row.period, [])).toStrictEqual([])
  })

test('keeps only the newest of a day', () => {
  const names = ['archive-2026-05-16-07-39', 'archive-2026-05-16-14-25']
  expect(findOld(names)).toStrictEqual(['archive-2026-05-16-07-39'])
})

test('keeps a complete backup over a newer bad one', () => {
  const names = [
    'archive-2026-05-16-07-39',
    'archive-2026-05-16-14-25',
    'archive-2026-05-16-18-00-bad'
  ]
  expect(findOld(names)).toStrictEqual([
    'archive-2026-05-16-07-39',
    'archive-2026-05-16-18-00-bad'
  ])
})

test('keeps the newest bad backup of a day with no complete one', () => {
  const names = ['archive-2026-05-16-07-39-bad', 'archive-2026-05-16-14-25-bad']
  expect(findOld(names)).toStrictEqual(['archive-2026-05-16-07-39-bad'])
})

test("keeps a month's last complete backup over a later bad day", () => {
  // January is past the 30 days.
  const names = [
    'archive-2026-01-30-07-00',
    'archive-2026-01-31-07-00-bad',
    ...newDays('2026-02-01', '2026-03-02')
  ]
  expect(findOld(names)).toStrictEqual(['archive-2026-01-31-07-00-bad'])
})

test('keeps 30 days, then the newest of each month', () => {
  // March 31 is one of the 30 days. March 30 isn't, and isn't March's newest.
  const names = newDays('2026-02-26', '2026-04-29')
  const want = [
    ...newDays('2026-02-26', '2026-02-27'),
    ...newDays('2026-03-01', '2026-03-30')
  ]
  expect(findOld(names)).toStrictEqual(want)
})

test('keeps 24 months, then the newest of each year', () => {
  const names = [2023, 2024, 2025, 2026].flatMap(year =>
    Array.from(
      {length: 12},
      (_, i) => `archive-${year}-${String(i + 1).padStart(2, '0')}-28-07-00`
    )
  )
  // with one a month, the last 30 days with a backup reach back to 2024-07.
  const want = names.slice(0, 18).filter(name => !name.includes('-12-'))
  expect(findOld(names)).toStrictEqual(want)
})

test('a long gap costs nothing', () => {
  const names = ['archive-2026-04-13-22-10', 'archive-2031-11-23-07-48']
  expect(findOld(names)).toStrictEqual([])
})

test('no backups', () => expect(findOld([])).toStrictEqual([]))

test('11 years of daily backups, pruned daily', () => {
  let names: string[] = []
  const countsByYear: {[year: string]: number} = {}
  for (const name of newDays('2027-01-01', '2037-12-31')) {
    names.push(name)
    const old = new Set(findOld(names))
    expect(old.has(name)).toBe(false)
    names = names.filter(name => !old.has(name))
    countsByYear[name.slice(8, 12)] = names.length
  }
  // 30 days, 23 months before this one, and each year before those.
  expect(countsByYear).toStrictEqual({
    2027: 41,
    2028: 53,
    2029: 54,
    2030: 55,
    2031: 56,
    2032: 57,
    2033: 58,
    2034: 59,
    2035: 60,
    2036: 61,
    2037: 62
  })
})

for (const row of [
  {in: 0, want: /is complete\.$/},
  {in: 24, want: /vanished/},
  {in: 23, want: /has problems/}
])
  test(`rsync exit ${row.in} can be kept, and says how it went`, () =>
    expect(formatResult(row.in)).toMatch(row.want))

for (const code of [1, 11, 12, 20, 25, 30, null])
  test(`rsync exit ${code} can't be kept`, () =>
    expect(formatResult(code)).toBe(undefined))

test('diff is in plain words, with full paths', () => {
  const out = [
    'del. home/user/gone',
    'send /home/user/a',
    'send /home/user/send del. b',
    ''
  ].join('\n')
  const want = [
    'deleted /home/user/gone',
    'changed /home/user/a',
    'changed /home/user/send del. b',
    ''
  ].join('\n')
  expect(formatDiff(out)).toBe(want)
})

test('report', () => {
  const names = [
    'archive-2026-11-30-07-05',
    'archive-2026-12-10-12-31',
    'archive-2026-12-10-15-12',
    'archive-2026-12-11-07-00-bad'
  ]
  const want = [
    '2026-11-30 07:05 keep',
    styleText('bold', '2026-12-10 12:31 delete'),
    '2026-12-10 15:12 keep',
    '2026-12-11 07:00 bad keep'
  ].join('\n')
  expect(formatReport(names, ['archive-2026-12-10-12-31'])).toBe(want)
})

test('backs up, then detaches the encrypted disk', () => {
  using box = new Box()
  box.write('a', 'one')
  box.write('node_modules/b', 'skipped')
  const run = box.run()
  expect(run.out).toContain('the backup is complete.')
  expect(run.out).toContain('safe to unplug.')
  expect(run.code).toBe(0)
  const [name] = box.backups
  expect(box.read(name!, 'a')).toBe('one')
  expect(box.read(name!, 'node_modules/b')).toBe(undefined)
  expect(
    box.calls.some(call => call.startsWith('btrfs subvolume snapshot -r'))
  ).toBe(true)
  expect(box.calls.slice(-3)).toStrictEqual([
    'udisksctl unmount --block-device=/dev/mapper/open',
    'udisksctl lock --block-device=/dev/locked',
    'udisksctl power-off --block-device=/dev/locked'
  ])
})

for (const row of [
  {keys: '\n', want: 1},
  {keys: 'Y\n', want: 1},
  {keys: 'n\n', want: 0},
  {keys: 'No\n', want: 0},
  // ctrl-d, or no terminal.
  {keys: '', want: 0}
])
  test(`${JSON.stringify(row.keys)} at the first prompt makes ${row.want}`, () => {
    using box = new Box()
    const run = box.run([], row.keys)
    expect(run.out.includes('nothing was backed up')).toBe(!row.want)
    expect(run.code).toBe(row.want ? 0 : 1)
    expect(box.backups.length).toBe(row.want)
    expect(box.calls.some(call => call.startsWith('gnome-screenshot'))).toBe(
      !!row.want
    )
  })

test('refuses to start while another backup is running', () => {
  using box = new Box()
  const second = box.home('second.text')
  // the first run's copy starts a second run, once.
  box.fake(
    'rsync',
    `[ -e '${second}' ] ||
      '${process.execPath}' '${box.bin('../backup.ts')}' <<< '' &> '${second}'
    /usr/bin/rsync "$@"`
  )
  expect(box.run().code).toBe(0)
  expect(readFileSync(second, 'utf8')).toContain('another backup is running')
  expect(box.backups.length).toBe(1)
})

test('refuses to make a backup that would sort before the newest', () => {
  using box = new Box()
  mkdirSync(box.disk('archive-2099-01-01-00-00'))
  const run = box.run()
  expect(run.out).toContain('check the clock and time zone')
  expect(run.code).toBe(1)
  expect(readdirSync(box.disk(''))).toStrictEqual(['archive-2099-01-01-00-00'])
})

test('the exclude list is optional, and the prompt says if it is used', () => {
  using box = new Box()
  box.write('node_modules/b', 'b')
  expect(box.run().out).toContain("excluding what's in ")
  expect(box.read(box.backups[0]!, 'node_modules/b')).toBe(undefined)
  box.age('archive-2026-01-01-07-00')
  rmSync(box.home('bin/backup-excludes.rsync'))
  const run = box.run()
  expect(run.out).toContain('excluding nothing')
  expect(run.code).toBe(0)
  expect(box.read(box.backups[1]!, 'node_modules/b')).toBe('b')
  expect(box.run(['diff']).code).toBe(0)
})

test('--no-detach keeps the disk attached', () => {
  using box = new Box()
  expect(box.run(['--no-detach']).code).toBe(0)
  expect(box.backups.length).toBe(1)
  expect(box.calls.join('\n')).not.toContain('udisksctl')
})

test('a busy disk keeps the backup, and says not to unplug', () => {
  using box = new Box()
  box.fake('udisksctl', 'exit 1')
  const run = box.run()
  expect(run.out).toContain("isn't safe to unplug")
  expect(run.out).not.toContain('safe to unplug.\n')
  expect(run.code).toBe(1)
  expect(box.backups.length).toBe(1)
})

test("says why the disk couldn't be detached", () => {
  using box = new Box()
  box.fake('lsblk', 'echo /dev/mapper/open')
  const run = box.run()
  expect(run.out).toContain('no encrypted disk under /dev/mapper/open')
  expect(run.out).toContain("isn't safe to unplug")
  expect(run.code).toBe(1)
})

test('a second backup has the changes, and the first is untouched', () => {
  using box = new Box()
  box.write('a', 'one')
  box.write('gone', 'gone')
  box.run()
  box.age('archive-2026-01-01-07-00')
  box.write('a', 'two!')
  rmSync(box.home('gone'))
  expect(box.run().code).toBe(0)
  const [first, second] = box.backups
  expect(box.read(first!, 'a')).toBe('one')
  expect(box.read(first!, 'gone')).toBe('gone')
  expect(box.read(second!, 'a')).toBe('two!')
  expect(box.read(second!, 'gone')).toBe(undefined)
})

test('copies a change of the same size within the same second', () => {
  using box = new Box()
  box.write('a', 'one')
  utimesSync(box.home('a'), 1_800_000_000.25, 1_800_000_000.25)
  box.run()
  box.age('archive-2026-01-01-07-00')
  box.write('a', 'two')
  utimesSync(box.home('a'), 1_800_000_000.75, 1_800_000_000.75)
  box.run()
  expect(box.read(box.backups[1]!, 'a')).toBe('two')
})

test('replacing one of two hard-linked files leaves the other alone', () => {
  using box = new Box()
  box.write('a', 'one')
  linkSync(box.home('a'), box.home('b'))
  box.run()
  box.age('archive-2026-01-01-07-00')
  rmSync(box.home('b'))
  box.write('b', 'two!')
  box.run()
  expect(box.read(box.backups[1]!, 'a')).toBe('one')
  expect(box.read(box.backups[1]!, 'b')).toBe('two!')
})

test('writes only the changed part of a file, in place', () => {
  using box = new Box()
  box.write('a', 'one\n'.repeat(100_000))
  box.run()
  box.age('archive-2026-01-01-07-00')
  const file = join(box.disk('archive-next'), box.home('a'))
  const {ino} = statSync(file)
  box.write('a', `${'one\n'.repeat(100_000)}two`)
  expect(box.run().out).not.toContain('Matched data: 0 bytes')
  expect(statSync(file).ino).toBe(ino)
})

test("deletes a folder that couldn't be read at the last backup", () => {
  using box = new Box()
  box.write('locked/a', 'one')
  box.write('gone', 'gone')
  box.run()
  box.age('archive-2026-01-01-07-00')
  chmodSync(box.home('locked'), 0)
  expect(box.run([], '\nn\n').out).toContain('Permission denied')
  chmodSync(box.home('locked'), 0o755)
  rmSync(box.home('locked'), {recursive: true})
  rmSync(box.home('gone'))
  expect(box.run().code).toBe(0)
  const name = box.backups[1]!
  expect(existsSync(join(box.disk(name), box.home('locked')))).toBe(false)
  expect(box.read(name, 'gone')).toBe(undefined)
})

test('copies extended attributes', () => {
  using box = new Box()
  box.write('a', 'one')
  Bun.spawnSync(['gio', 'set', box.home('a'), 'xattr::note', 'hi'])
  box.run()
  const file = join(box.disk(box.backups[0]!), box.home('a'))
  const attr = Bun.spawnSync(['gio', 'info', '--attributes=xattr::note', file])
  expect(attr.stdout.toString()).toContain('xattr::note: hi')
})

test('copies ACLs', () => {
  using box = new Box()
  box.write('a', 'one')
  Bun.spawnSync(['setfacl', '--modify=user:nobody:r', box.home('a')])
  box.run()
  const file = join(box.disk(box.backups[0]!), box.home('a'))
  const acl = Bun.spawnSync(['getfacl', '--absolute-names', file])
  expect(acl.stdout.toString()).toContain('user:nobody:r--')
})

test('a bad backup is the newest for the clock check, diff, and prune', () => {
  using box = new Box()
  box.fake('rsync', '')
  mkdirSync(box.disk('archive-2099-01-01-07-00'))
  mkdirSync(box.disk('archive-2099-01-01-09-00-bad'))
  expect(box.run().out).toContain('archive-2099-01-01-09-00-bad, isn')
  box.run(['diff'])
  expect(box.calls.at(-1)).toEndWith(box.disk('archive-2099-01-01-09-00-bad'))
  expect(box.run(['prune'], 'y\n').code).toBe(0)
  expect(box.backups).toStrictEqual(['archive-2099-01-01-07-00'])
})

test('starts from the newest backup when there is no `archive-next`', () => {
  using box = new Box()
  mkdirSync(box.disk('archive-2025-01-01-07-00'))
  box.run()
  box.age('archive-2026-01-01-07-00')
  rmSync(box.disk('archive-next'), {recursive: true})
  expect(box.run().code).toBe(0)
  expect(box.calls).toContain(
    `btrfs subvolume snapshot ${box.disk('archive-2026-01-01-07-00')} ${box.disk('archive-next')}`
  )
})

test('an interrupted copy is no backup, and the next run picks it up', () => {
  using box = new Box()
  box.write('a', 'one')
  box.write('b', 'two')
  // copies one file, then dies.
  box.fake('rsync', '/usr/bin/rsync "$@" --exclude=b; kill -9 $$')
  const run = box.run()
  expect(run.out).toContain('no backup made (rsync SIGKILL)')
  expect(run.code).toBe(1)
  expect(box.backups).toStrictEqual([])
  expect(box.read('archive-next', 'a')).toBe('one')
  expect(box.calls.join('\n')).not.toContain('udisksctl')

  box.fake('rsync', '/usr/bin/rsync "$@"')
  expect(box.run().code).toBe(0)
  expect(box.read(box.backups[0]!, 'a')).toBe('one')
  expect(box.read(box.backups[0]!, 'b')).toBe('two')
  const created = `btrfs subvolume create ${box.disk('archive-next')}`
  expect(box.calls.filter(call => call === created).length).toBe(1)
})

test("ctrl-c doesn't lose the errors so far", () => {
  using box = new Box()
  box.write('tmp/system-diagnostics/rsync.text', 'old')
  box.fake('rsync', 'echo "read error" >&2; /usr/bin/sleep .5; kill -INT $PPID')
  expect(box.run().code).toBe(null)
  const errors = box.home('tmp/system-diagnostics/rsync.text')
  expect(readFileSync(errors, 'utf8')).toBe('read error\n')
})

test('shows errors during the copy, not only after it', () => {
  using box = new Box()
  // killed before the copy ends, so only the live output can have it.
  box.fake('rsync', 'echo "read error" >&2; /usr/bin/sleep .5; kill -9 $PPID')
  expect(box.run().out).toContain('read error')
  expect(box.backups).toStrictEqual([])
})

test('asks before keeping a backup with an unreadable file', () => {
  using box = new Box()
  box.write('secret', 'secret')
  chmodSync(box.home('secret'), 0)
  const no = box.run([], '\nn\n')
  expect(no.out).toContain('Permission denied')
  expect(no.code).toBe(1)
  expect(box.backups).toStrictEqual([])

  const yes = box.run([], '\ny\n')
  expect(yes.out).toContain('the backup has problems.')
  expect(yes.out).not.toContain('the backup is complete')
  expect(yes.out).toContain('safe to unplug.\n')
  expect(yes.code).toBe(1)
  expect(box.backups.join()).toMatch(/^archive-[\d-]{16}-bad$/)
})

for (const row of [
  {keys: 'y', want: 1},
  {keys: ' YES ', want: 1},
  // an enter typed during the copy isn't an answer.
  {keys: '\n\ny', want: 1},
  {keys: 'huh\ny', want: 1},
  {keys: 'no', want: 0},
  {keys: '\n\nn', want: 0},
  {keys: '', want: 0}
])
  test(`${JSON.stringify(row.keys)} keeps ${row.want} with problems`, () => {
    using box = new Box()
    box.write('secret', 'secret')
    chmodSync(box.home('secret'), 0)
    expect(box.run([], `\n${row.keys}\n`).code).toBe(1)
    expect(box.backups.length).toBe(row.want)
  })

test('a bad backup fails with --no-detach too', () => {
  using box = new Box()
  box.write('secret', 'secret')
  chmodSync(box.home('secret'), 0)
  expect(box.run(['--no-detach'], '\ny\n').code).toBe(1)
  expect(box.backups.join()).toEndWith('-bad')
})

test('says how long it took', () => {
  using box = new Box()
  box.fake('rsync', '/usr/bin/sleep 1')
  expect(box.run().out).toMatch(/is complete\. it took 00:00:0[1-9]\./)
})

test("each backup has its own copy's errors", () => {
  using box = new Box()
  // read after `tmp/` is copied.
  box.write('z/secret', 'secret')
  chmodSync(box.home('z/secret'), 0)
  box.run([], '\ny\n')
  box.age('archive-2026-01-01-07-00')
  chmodSync(box.home('z/secret'), 0o644)
  box.run()
  const [first, second] = box.backups
  const path = 'tmp/system-diagnostics/rsync.text'
  expect(box.read(first!, path)).toContain('Permission denied')
  expect(box.read(second!, path)).toBe('')
})

test('keeps a backup when files vanish during the copy', () => {
  using box = new Box()
  box.fake('rsync', '/usr/bin/rsync "$@"; echo "vanished: x" >&2; exit 24')
  const run = box.run()
  expect(run.out).toContain('vanished: x')
  expect(run.code).toBe(0)
  expect(box.backups.join()).toMatch(/^archive-[\d-]{16}$/)
})

test('a disk with errors is refused before copying', () => {
  using box = new Box()
  box.diskErrors(1)
  const run = box.run()
  expect(run.out).toContain('the disk has had errors')
  expect(run.code).toBe(1)
  expect(box.calls.join('\n')).not.toContain('btrfs')
})

test('a disk error during the copy makes no backup', () => {
  using box = new Box()
  box.fake(
    'rsync',
    `/usr/bin/rsync "$@"; echo 'write_errs 1' > '${box.errorsPath}'`
  )
  const run = box.run()
  expect(run.out).toContain('the disk has had errors')
  expect(run.code).toBe(1)
  expect(box.backups).toStrictEqual([])
})

test('a disk without btrfs is refused', () => {
  using box = new Box()
  box.fake('findmnt', 'echo "ext4 id /dev/mapper/open"')
  const run = box.run()
  expect(run.out).toContain('is on ext4, not btrfs')
  expect(run.code).toBe(1)
  expect(readdirSync(box.disk(''))).toStrictEqual([])
})

for (const cmd of ['gnome-screenshot', 'dpkg', 'code'])
  test(`stops before copying if ${cmd} fails`, () => {
    using box = new Box()
    box.fake(cmd, 'echo broken; exit 1')
    const run = box.run()
    expect(run.out).toContain('failed: broken')
    expect(run.code).toBe(1)
    expect(readdirSync(box.disk(''))).toStrictEqual([])
  })

test('lists other diagnostics that fail, and carries on', () => {
  using box = new Box()
  const run = box.run()
  expect(run.out).toMatch(/these diagnostics failed: npm, /)
  expect(run.code).toBe(0)
})

test('diff lists changes, even of the same size and time, and makes none', () => {
  using box = new Box()
  const files = ['a', 'gone', 'same', 'touched', 'damaged']
  mkdirSync(box.disk('archive-2025-01-01-07-00'))
  for (const file of files) box.write(file, 'one')
  utimesSync(box.home('damaged'), 1_800_000_000, 1_800_000_000)
  box.run()
  box.write('a', 'two')
  rmSync(box.home('gone'))
  utimesSync(box.home('touched'), 1_800_000_000, 1_800_000_000)
  box.write('damaged', 'two')
  utimesSync(box.home('damaged'), 1_800_000_000, 1_800_000_000)
  box.write('node_modules/b', 'skipped')
  const run = box.run(['diff'])
  expect(run.out.trim().split('\n').sort()).toStrictEqual([
    `changed ${box.home('a')}`,
    `changed ${box.home('damaged')}`,
    `deleted ${box.home('gone')}`
  ])
  expect(run.code).toBe(0)
  expect(box.read(box.backups[1]!, 'a')).toBe('one')
  expect(box.read(box.backups[1]!, 'gone')).toBe('one')
})

test('a newly excluded file leaves the next backup, but diff never calls it deleted', () => {
  using box = new Box()
  box.write('big/a', 'one')
  box.run()
  box.age('archive-2026-01-01-07-00')
  box.write('bin/backup-excludes.rsync', 'node_modules/\nbig/\n')
  expect(box.run(['diff']).out).not.toContain('big')
  box.run()
  expect(box.read(box.backups[1]!, 'big/a')).toBe(undefined)
})

test('diff fails if btrfs counted an error while it read the backup', () => {
  using box = new Box()
  box.run()
  // rsync lists a file that it can't read as changed, and exits 0.
  box.fake('rsync', `echo 'send /a'; echo 'read_errs 1' > '${box.errorsPath}'`)
  const run = box.run(['diff'])
  expect(run.out).toContain('changed /a')
  expect(run.out).toContain('the disk has had errors')
  expect(run.code).toBe(1)
})

test('diff lists changes as it finds them, so ctrl-c loses none', () => {
  using box = new Box()
  box.run()
  box.fake('rsync', "echo 'send /a'; /usr/bin/sleep .5; kill -INT $PPID")
  const run = box.run(['diff'])
  expect(run.out).toContain('changed /a')
  expect(run.code).toBe(null)
})

test('diff says how rsync ended', () => {
  using box = new Box()
  box.run()
  box.fake('rsync', 'kill -9 $$')
  expect(box.run(['diff']).out).toContain('rsync SIGKILL')
})

test('diff ignores an unfinished backup', () => {
  using box = new Box()
  box.write('a', 'one')
  box.run()
  writeFileSync(join(box.disk('archive-next'), box.home('a')), 'half')
  expect(box.run(['diff']).out).not.toContain(box.home('a'))
})

test("diff fails if a folder can't be read", () => {
  using box = new Box()
  box.write('secret/a', 'one')
  box.run()
  chmodSync(box.home('secret'), 0)
  const run = box.run(['diff'])
  chmodSync(box.home('secret'), 0o755)
  expect(run.out).toContain("some files couldn't be compared")
  expect(run.code).toBe(1)
})

test('prune deletes only old backups, and only after a y', () => {
  using box = new Box()
  const names = [
    'archive-2026-01-01-07-00',
    'archive-2026-01-01-08-00',
    'archive-2026-01-02-07-00'
  ]
  for (const name of [...names, 'archive-next', 'other'])
    mkdirSync(box.disk(name))
  const no = box.run(['prune'], '\n')
  expect(no.out).toContain('delete 1 of 3 backups permanently?')
  expect(box.backups).toStrictEqual([...names, 'other'])

  expect(box.run(['prune'], 'yes\n').code).toBe(0)
  expect(box.backups).toStrictEqual([names[1]!, names[2]!, 'other'])
  expect(existsSync(box.disk('archive-next'))).toBe(true)
})

test('scrub waits for btrfs to check the disk, and keeps it attached', () => {
  using box = new Box()
  expect(box.run(['scrub']).code).toBe(0)
  expect(box.calls).toStrictEqual([
    `sudo btrfs scrub start -B ${dirname(box.disk('x'))}`,
    `btrfs scrub start -B ${dirname(box.disk('x'))}`
  ])
})

test("ctrl-c while prune frees the space isn't a failure", () => {
  using box = new Box()
  for (const hour of ['07', '08'])
    mkdirSync(box.disk(`archive-2026-01-01-${hour}-00`))
  // sudo ends itself the way that the command ended.
  box.fake('sudo', '[[ $* != *" sync "* ]] || kill -INT $$; "$@"')
  const run = box.run(['prune'], 'y\n')
  expect(run.out).toContain('ctrl-c is safe')
  expect(run.out).not.toContain('failed')
  expect(run.code).toBe(130)
  expect(box.backups.length).toBe(1)
})

test('prune says so if a delete fails', () => {
  using box = new Box()
  for (const hour of ['07', '08'])
    mkdirSync(box.disk(`archive-2026-01-01-${hour}-00`))
  box.fake('sudo', 'exit 1')
  const run = box.run(['prune'], 'y\n')
  expect(run.out).toContain('failed')
  expect(run.out).not.toContain('freeing the space')
  expect(run.code).toBe(1)
})

test('prune asks nothing if nothing is old', () => {
  using box = new Box()
  const run = box.run(['prune'], 'y\n')
  expect(run.out).toContain('nothing to delete.')
  expect(box.calls).toStrictEqual([])
})

/** makes the `btrfs` stand-in fail for one subcommand, eg, `snapshot -r`. */
function failBtrfs(box: Box, cmd: string): void {
  const real = readFileSync(box.bin('btrfs'), 'utf8').split('\n').slice(2)
  box.fake(
    'btrfs',
    [`case "$2 $3" in '${cmd}'*) exit 1 ;; esac`, ...real].join('\n')
  )
}

for (const row of [
  {
    name: 'the disk is missing',
    setup: box => rmSync(box.disk(''), {recursive: true}),
    want: 1,
    backups: undefined
  },
  {
    name: "the disk can't be looked up",
    setup: box => box.fake('findmnt', 'exit 1'),
    want: 1,
    backups: 0
  },
  {
    name: 'there is already a backup from this minute',
    setup(box) {
      // two, in case the minute ends first.
      for (const wait of [0, 60_000])
        mkdirSync(box.disk(formatName(new Date(Date.now() + wait))))
    },
    want: 1,
    backups: 2
  },
  {
    name: "`archive-next` can't be made",
    setup: box => failBtrfs(box, 'create'),
    want: 1,
    backups: 0
  },
  {
    name: "the copy can't be flushed to the disk",
    setup: box => box.fake('sync', 'exit 1'),
    want: 1,
    backups: 0
  },
  {
    name: "the snapshot can't be taken",
    setup: box => failBtrfs(box, 'snapshot -r'),
    want: 1,
    backups: 0
  },
  {
    name: 'ctrl-c stops the copy',
    setup: box => box.fake('rsync', 'kill -INT $PPID; sleep .2'),
    want: null,
    backups: 0
  },
  {
    name: 'the disk is not encrypted',
    setup: box => box.fake('lsblk', 'echo /dev/mapper/open'),
    want: 1,
    backups: 1
  },
  {
    name: 'diff has no backup',
    args: ['diff'],
    setup() {},
    want: 1,
    backups: 0
  },
  {
    name: 'files vanish during diff',
    args: ['diff'],
    setup(box) {
      box.run()
      box.fake('rsync', 'exit 24')
    },
    want: 0,
    backups: 1
  },
  {
    name: 'scrub finds damage',
    args: ['scrub'],
    // btrfs's status for damage it can't repair.
    setup: box => box.fake('btrfs', 'exit 3'),
    want: 1,
    backups: 0
  },
  {
    name: 'prune has nothing to delete',
    args: ['prune'],
    setup: box => box.run(),
    want: 0,
    backups: 1
  },
  {
    name: 'prune is declined',
    args: ['prune'],
    keys: 'n\n',
    setup(box) {
      for (const hour of ['07', '08'])
        mkdirSync(box.disk(`archive-2026-01-01-${hour}-00`))
    },
    want: 0,
    backups: 2
  },
  {
    name: "prune can't free the space",
    args: ['prune'],
    keys: 'y\n',
    setup(box) {
      for (const hour of ['07', '08'])
        mkdirSync(box.disk(`archive-2026-01-01-${hour}-00`))
      failBtrfs(box, 'sync')
    },
    want: 1,
    backups: 1
  }
] as readonly ExitRow[])
  test(`exits ${row.want ?? 'by signal'} if ${row.name}`, () => {
    using box = new Box()
    row.setup(box)
    expect(box.run(row.args, row.keys).code).toBe(row.want)
    if (row.backups != null) expect(box.backups.length).toBe(row.backups)
  })

for (const args of [['dif'], ['--no-detatch'], ['prune', '--no-detach']])
  test(`${args.join(' ')} is refused`, () => {
    using box = new Box()
    const run = box.run(args, 'y\n')
    expect(run.out).toContain(`unknown command "${args.join(' ')}"`)
    expect(run.code).toBe(1)
    expect(box.calls).toStrictEqual([])
  })

/** a backup a day, both ends included. */
function newDays(first: string, last: string): string[] {
  const ret = []
  for (
    const day = new Date(first);
    day <= new Date(last);
    day.setUTCDate(day.getUTCDate() + 1)
  )
    ret.push(`archive-${day.toISOString().slice(0, 10)}-07-00`)
  return ret
}
