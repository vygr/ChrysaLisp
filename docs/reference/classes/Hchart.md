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

a bar of the chart at val, whose maximum is no less than that, in whole
units, and comes back down by (:update_scale)
```

### :update_scale

```code
(. hchart :update_scale) -> hchart

the marks as its maximum is, that first a part of the way down to
the most any bar now is, if that is less. One whose maximum is the
app's own, not of (:show_bar), stays
```

