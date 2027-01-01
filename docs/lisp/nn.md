# Neural Networks

`lib/nn/` is a neural network made from a description of its layers: run
forward, its gradients worked out, kept and made again, changed in shape
keeping what it learnt, and learnt by Adam, or by reinforcement where
what it does is judged only by what it earns. How its sums are
done, and why, is `docs/ai_digest/neural_networks.md`; the Digits app,
`apps/science/digits/`, trains one on handwritten digits.

```vdu
(import "lib/nn/model.inc")
(defq model (nn-model '((:input 784) (:dense 128 :relu) (:dense 10 :softmax)))
	params (nn-init model))
```

## A description

A description is a list of layers, the first the input, so many numbers or
c planes of h by w, and its loss last if it is not the one most are:

```code
((:input 784) (:dense 128 :relu) (:dense 10 :softmax))
((:input 1 28 28) (:conv 6 5 :tanh :pad 2) (:pool 2) (:dense 10 :softmax))
((:input 24) (:dense 48 :tanh) (:dense 2 :tanh) (:loss :mse))
```

* `(:dense width act [name])`: a layer of units, each of every number
  before it.

* `(:conv filters k act [:pad p] [:stride s] [:name n])`: filters k by k
  across all the planes before.

* `(:pool q [:name n])`: the average of each q by q block.

* `(:loss kind)`: `:cross_entropy`, the default, of chances, softmax the
  last layer's and no other's; or `:mse`, half the sum of the squares of
  how far each output is from what it should be, of a last layer of any
  activation but softmax, numbers to be got and not chances.

The activations are `:none`, `:relu`, `:sigmoid`, `:tanh` and `:softmax`.
`(nn-model)` throws for a description that is not one: a layer or a loss
there is none of, softmax anywhere but last of cross entropy, softmax of
`:mse`, a loss not last.

## A model

* `(nn-model description [kind]) -> model`: its numbers doubles, or
  `:floats` as a GPU has them. `(nn-params model)` how many numbers it
  has, `(nn-ins)` `(nn-outs)`, `(nn-kind)`, `(nn-loss-kind)`,
  `(nn-description)` what it was made of.

* `(nn-init model) -> params`: its numbers at random, one vector, each
  layer spread by how many feed a unit.

* `(nn-net model params) -> net`: the params as each layer's rows, the
  shape the sums take. `(nn-flat net)` them as one vector again.

* `(nn-scratch model)`: what a sample's sums are worked in, made once.

## Forward and back

* `(nn-forward model net x scratch) -> outputs`: a sample through it.

* `(nn-backward model net grads x scratch target) -> loss`: after its
  forward, the gradient of its loss added to grads, `(nn-zeros model)`
  made once and `(nn-clear grads)` between batches: the target a label,
  an index, of `:cross_entropy`, the numbers each output should be of
  `:mse`.

* `(nn-backward-error model net grads x scratch e) -> grads`: the gradient
  of any loss at all, e how it grows with each output, taken back through
  the last layer's activation, not softmax. A loss of its own, or one of
  reinforcement learning, is given its gradients so.

* `(nn-loss outputs label)`, `(nn-loss-mse outputs target)`: the losses.

## Many at once

`lib/nn/batch.inc` takes many samples through a network of dense layers in one
product of matrices a layer, some five times as quick a sample. Backgammon
judges all that may be done with a throw so, and learns from a whole game.

* `(nn-batch-net model params) -> net`: the layers made ready.

* `(nn-batch-forward net xs many) -> (acts ...)`: what each layer gives, xs
  the samples one after the other. The last is what comes out, a row for each
  output, a number of it for each sample.

* `(nn-batch-back net xs many acts errors) -> gradients`: of them all
  together, as the params are laid, errors how the loss of each grows with
  what came out, as that is laid. They are written over.

Training on a GPU, `lib/nn/gpu.inc`, sums the cross entropy only; a model
of `:mse` is not taken there, `(nn-gpu)` is `:nil` of it, and is trained
on the CPU.

## Kept

* `(nn-save model params stream)`, `(nn-load stream) -> (model params)`:
  the description, the kind and every number to the bit, a tree,
  `lib/collections/tree.inc`, so a trained network is a file an app ships
  with and makes again of it alone.

## A shape changed

`lib/nn/shape.inc` changes the shape of a network of dense layers, its
hidden layers ReLU, keeping what it has learnt as far as it can, as
Chen, Goodfellow and Shlens's Net2Net does: for a search of shapes that
goes on from what each has learnt, not from nothing.

* `(nn-reshape model params seed limits) -> (description params)`: a step
  of a seed within limits, `(least_depth most_depth step least_width
  most_width)`: a hidden layer added, as it passes on what it is given, so
  the network is as it was; one taken out, the two either side of it made
  one; a layer widened by copies of its units, so it is as it was; or
  narrowed, those it passes least on taken out; or more inputs given it,
  that it takes no notice of till it learns to.

* `(nn-widen)` `(nn-narrow)` `(nn-deepen)` `(nn-shallow)`
  `(nn-more-ins)`: each step, of
  its layers, `(nn-dense-layers model params)`, made a network again by
  `(nn-dense-net ins layers loss)`.

## Adam

`lib/nn/adam.inc`, Kingma and Ba 2015: params moved down their gradients,
each by its own step, its gradients' mean lately over how big they have
lately been.

* `(adam-make params) -> state`: its state, beside the params it moves.

* `(adam-step params grads state rate) -> params`: a step, in place.

## Reinforcement learning

`lib/nn/rl.inc` is an agent, a network that acts and learns from what its
acts earn, actor and critic in one, by PPO, Schulman et al. 2017, its
advantages by GAE. Its outputs are its heads in order, then its value,
what it expects to earn from where it is; its last layer of no
activation, `:none`, and its loss `:mse`.

```vdu
(import "lib/nn/rl.inc")
(defq model (nn-model '((:input 30) (:dense 32 :relu) (:dense 5 :none) (:loss :mse)))
	agent (rl-agent model (nn-init model) '((:gauss 1) (:choice 3)) seed))
(while racing
	(defq obs (see) acted (rl-act agent obs))
	(do (first acted))
	(rl-keep agent obs acted (earned)))
(rl-end agent 0d)
(rl-learn agent)
```

* `(rl-agent model params heads seed [spreads keep rate]) -> agent`: a
  head `(:gauss n)` is n numbers each drawn from a bell about the tanh of
  its output, its spread learnt with it; `(:choice n)` one of n, by the
  softmax of its outputs. Its numbers at random are of the seed, so it
  acts the same on every node. keep, 0 to below 1, is how much of a
  bell's noise is kept from one act to the next, the rest fresh, so a try
  lasts several acts while each act is still drawn from its own bell: an
  agent whose acts only tell over many of them, a foot on a brake, finds
  them so. rate is its rate of learning, else `+rl_rate`.

* `(rl-act agent obs) -> (action logp value)`: each head's act drawn as
  its chances have it, the log of the chance of all of it, and its value.
  `(rl-best agent obs) -> action`: its likeliest, as when it is not
  learning.

* `(rl-keep agent obs acted earned)`: what an act earned. `(rl-end agent
  value)`: a run of acts ended, value 0 if for good, its value there if cut
  short.

* `(rl-learn agent) -> (loss acts)`: all it was told learnt from, a few
  passes in batches, each a step of Adam down the clipped loss, and
  forgotten. Its numbers, the discount, GAE's lambda, the clip, the
  weights of the value and the entropy, the passes, batch and rate, are
  fixed, `+rl_` at its head, the usual of PPO.

### One of many, or none

`lib/nn/chooser.inc` chooses among things, any number of them and in any order, each
a row of numbers. A small network, the eye, makes 32 numbers of each row; those of all of
them added up are the overview; and the judge says what each is worth by its own
numbers and the overview, so three that are together are seen to be three. A choice is
one of them, or none, that is worth 0. There may be more than one choice to make of the
same things. The Robots demo has two of these, for whom to shoot at and where to go.

```vdu
(import "lib/nn/chooser.inc")
;rows of 27 numbers, and two choices to make of them
(defq models (chooser-models 27 2) net (chooser-net models (chooser-params models)) them (Choices many))
(while playing
	;the second choice is not to be made just now
	(bind '(choice outs) (chooser-choose net rows '(:t :nil) (const rnd-unit)))
	(do which (elem-get choice +choice_picks))
	(. (. them :add which choice) :pay which (earned)))
(bind '(net loss count) (chooser-learn net (. them :told) +rl_rate 4))
```

* `(chooser-models inputs choices [wide]) -> models`, `(chooser-params models [lean]) ->
  params`, `(chooser-net models params) -> net`: what it is, the numbers of a new one, and
  one to be run. With a lean of -4 none is chosen as often as fifty rows together.

* `(chooser-outs net rows) -> (outs value made view)`: what each row is worth, a number for each
  choice, as it is used once it has learnt: the one worth most, if that is more than 0.

* `(chooser-choose net rows may rnd) -> (choice outs)`: choices made by their chances, as it
  learns, a `+choice`, its picks each the number of a row, -1 for none, or `:nil` of one that
  may not be made.

* `(Choices many)`: what so many choose and earn, one after another: `(:add which choice)`,
  `(:pay which much)`, `(:end which)`, and `(:told)`, the runs to learn from.

* `(chooser-learn net runs rate passes [copy later trace]) -> (net loss many)`: all of it learnt
  from by PPO, or with copy to do as was done, whatever came of it. The numbers of the net
  are changed where they are.

### Thousands at once, on the GPU

`lib/nn/rl_gpu.inc` is the same learning by the same sums for many actors
that share one network, all of it on the GPU: thousands of robots that learn
to walk. What the actors are and what their acts do is the app's own
kernels, an index an actor, and nothing they see or do comes back to the
CPU. Its network is of dense layers, its acts numbers, one `(:gauss n)` head.

A run is so many steps of all of them. At each step a kernel of the app
writes what each sees, the network says what each does, and the app's
kernels do it and write what it earned.

```vdu
(import "lib/nn/rl_gpu.inc")
(defq rlg (rl-gpu model params 2048 16 8192))
(times turns
	(defq turn (!))
	(times 16
		;the app's kernel writes at (rl-gpu-seen rlg (!)) of :obs
		(defq tickets (rl-gpu-act rlg (!) (+ (* turn 16) (!))))
		;the app's kernels do what is at (rl-gpu-done rlg (!)) of :told,
		;and write at (rl-gpu-paid rlg (!)) of :earned
		(rl-gpu-wait tickets))
	;the app's kernel writes what each sees now, at (rl-gpu-seen rlg 16)
	(rl-gpu-learn rlg turn +rl_rate))
(bind '(params spreads) (rl-gpu-read rlg))
```

* `(rl-gpu model params actors run batch [spreads]) -> :nil | rlg`: so many
  actors, `run` steps of them learnt from at a time, `batch` acts at once.
  `:nil` with no GPU. `(rl-gpu-params rlg params [spreads])` gives it another
  network, `(rl-gpu-read rlg) -> (params spreads)` has its own back, and
  `(rl-gpu-free rlg)` lets go of it.

* `(rl-gpu-buf rlg which) -> buffer`: a buffer of it for the app's kernels,
  `+rl_buf_obs`, `+rl_buf_told` or `+rl_buf_earned`, and `(rl-gpu-seen rlg
  step)`, `(rl-gpu-done rlg step)` and `(rl-gpu-paid rlg step)` which number
  of each the first actor's of a step starts at. A row of `:told` is
  `(rl-gpu-row rlg)` numbers, the act first and then a `+rl_more`. Of `:earned`
  it is an `+rl_earned`: what was paid, and how it ended, an `+rl_end`,
  `+rl_end_on` if it goes on, `+rl_end_good` if it ended there for good,
  `+rl_end_short` if it was cut short. Those names are in `lib/nn/rl_rows.inc`,
  for the app's Lisp and its kernels alike.

* `(rl-gpu-act rlg step seed [best]) -> (ticket ...)`: what each does,
  drawn by its chances, of a seed no other step has, or its likeliest.
  `(rl-gpu-wait tickets)` waits for it.

* `(rl-gpu-learn rlg seed rate [passes gamma lambda entropy]) -> (loss moved
  earned value)`: the run learnt from. Its loss, how far the chances of its
  acts moved, by which a rate may be set, and what an act earned and was
  thought worth.

## Tests

`tests/lib/nn/model.lisp`: every gradient against the slope of its loss,
of `:cross_entropy` and `:mse`, the gradient of an error the loss's of the
same, a model kept and made again to the bit;
`tests/lib/nn/shape.lisp`, every change of shape giving what the
network gave before; `tests/lib/nn/rl.lisp`, Adam to the foot of a
bowl, every slope of the PPO loss against the loss either side of it, GAE
by hand, and an agent learning the acts that earn;
`tests/lib/nn/gpu.lisp`, the GPU against the Lisp;
`tests/lib/nn/rl_gpu.lisp`, the gains and the gradient of the actors on the
GPU against the CPU's agent, and that they learn.
