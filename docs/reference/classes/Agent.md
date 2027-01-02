# Agent

```image
docs/reference/classes/Agent.cwb
```

```code
(Agent url model lambda [session key]) -> agent

one that asks the Model service, and has hands: a new session, or one there is by its id, "last" the last spoken in.
What it does is told as it does it, (agent_told kind text): as (chat-ask) has it, and a command it runs, :command,
and what came of that, :output. If that gives :stop it leaves off. A change it would make is told as :change, its
diffs, and is made only if that gives :yes.
A picture to be shown is told as :picture, its path, and a piece of a file as :piece, if that gives :shown it was
```

### :call

```code
(. agent :call (id name given)) -> str

what came of one tool it called
```

### :change

```code
(. agent :change line) -> str

an edit: made to copies, shown, and made to the files if that is what is wanted
```

### :say

```code
(. agent :say text) -> :nil | why

something said to it, and all it does about that, :nil if it came to an end of its own accord
```

### :show

```code
(. agent :show (path ...) from to) -> str

pictures, or a piece of one file, for the user to look at, if who is told has a place for them
```

### :show_piece

```code
(. agent :show_piece path from to) -> str

a file, or from the first line with a text to the one with another, to the next empty line if that is ""
```

### :turn

```code
(. agent :turn key value ...) -> answer
```

