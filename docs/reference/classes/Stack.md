# Stack

```image
docs/reference/classes/Stack.cwb
```

## Flow

```code
(Stack tabs) -> stack
```

### :action

```code
(. stack :action event) -> stack
```

### :add_child

```code
(. stack :add_child child) -> stack
```

### :add_tab

```code
(. stack :add_tab tab child) -> stack

a tab more at the end, named tab, its page child; the buttons laid
out again, the bar the size it was, and the page put in its place,
as a layout of the stack does neither
```

### :get_radio_bar

### :get_stack_children

### :get_stack_flow

### :remove_tab

```code
(. stack :remove_tab tab_index) -> stack

the tab at tab_index and its page taken out, those after it one
place on; the first shown if it was the one shown
```

### :show_tab

```code
(. stack :show_tab tab_index) -> stack
```

