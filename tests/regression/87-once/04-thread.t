  $ goblint --set ana.activated[+] pthreadOnce --set ana.race.graph-coloring greedy --enable warn.deterministic 04-thread.c
  [Warning][Race] Memory location g (race with conf. 110): (04-thread.c:5:5-5:6)
    Safe subset 1:
      write with thread:[main, t_fun@04-thread.c:52:3-52:40, t_other@04-thread.c:29:3-29:43], onces:(active:{}, seen:{i_once}) (conf. 110)  (exp: & g) (04-thread.c:13:3-13:9)
    Safe subset 2:
      write with thread:[main, t_other@04-thread.c:29:3-29:43], onces:(active:{}, seen:{i_once}) (conf. 110)  (exp: & g) (04-thread.c:13:3-13:9)
    Safe subset 3:
      write with thread:[main, t_fun@04-thread.c:52:3-52:40], mhp:{created={[main, t_fun@04-thread.c:52:3-52:40, t_other@04-thread.c:29:3-29:43]}}, onces:(active:{once}, seen:{i_once}) (conf. 110)  (exp: & g) (04-thread.c:30:3-30:9)
      write with thread:[main], mhp:{created={[main, t_other@04-thread.c:29:3-29:43], [main, t_fun@04-thread.c:52:3-52:40]}}, onces:(active:{once}, seen:{i_once}) (conf. 110)  (exp: & g) (04-thread.c:30:3-30:9)
  [Info][Race] Memory locations race summary:
    safe: 2
    vulnerable: 0
    unsafe: 1
    total memory locations: 3
  [Info][Deadcode] Logical lines of code (LLoC) summary:
    live: 29
    dead: 0
    total lines: 29
