module counter {
  type Action = Init | Inc | Dec

  var n: int
  var lastAction: Action

  action init = all { n' = 0, lastAction' = Init }
  action inc = all { n < 3, n' = n + 1, lastAction' = Inc }
  action dec = all { n > 0, n' = n - 1, lastAction' = Dec }
  action step = any { inc, dec }

  run happy = init.then(inc)
  run happyPath = init.then(inc).then(inc)
}
