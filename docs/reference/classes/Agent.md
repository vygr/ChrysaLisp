# Agent

```image
docs/reference/classes/Agent.cwb
```

```code
(Agent url model lambda [session]) -> agent

one that asks the Model service, and has hands: a new session, or one there is by its id, "last" the last spoken in.
What it does is told as it does it, (agent_told kind text): as (chat-ask) has it, and a command it runs, :command,
and what came of that, :output. If that gives :stop it leaves off
```

### :call

```code
(. agent :call (id name given)) -> str

what came of one tool it called
```

### :say

```code
(. agent :say text) -> :nil | why

something said to it, and all it does about that, :nil if it came to an end of its own accord
```

### :turn

```code
(. agent :turn key value ...) -> answer
```

