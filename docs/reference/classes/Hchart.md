# Hchart

```image
docs/reference/classes/Hchart.cwb
```

## Flow

```code
(Hchart title num_marks) -> hchart
```

### :add_bar

```code
(. hchart :add_bar) -> progress
```

### :get_bar_grid

### :layout_bars

```code
(. hchart :layout_bars) -> hchart
```

### :show_bar

```code
(. hchart :show_bar bar val unit) -> hchart

a bar of the chart at val, whose maximum is the most any has been, in
whole units
```

### :update_scale

```code
(. hchart :update_scale) -> hchart
```

