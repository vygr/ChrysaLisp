# Neural Networks

`lib/nn/` is a neural network made from a description of its layers: run
forward, its gradients worked out, kept and made again, and bettered by
evolution strategies where there is no gradient to take. How its sums are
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

Training on a GPU, `lib/nn/gpu.inc`, sums the cross entropy only; a model
of `:mse` is not taken there, `(nn-gpu)` is `:nil` of it, and is trained
on the CPU.

## Kept

* `(nn-save model params stream)`, `(nn-load stream) -> (model params)`:
  the description, the kind and every number to the bit, a tree,
  `lib/collections/tree.inc`, so a trained network is a file an app ships
  with and makes again of it alone.

## Evolution strategies

`lib/nn/es.inc` betters params by trying them, for what has no gradient
to take, a race say: OpenAI's evolution strategies, Salimans et al. 2017.

```vdu
(import "lib/nn/es.inc")
(times steps
	(defq trials (map! (lambda ()
			(defq seed (next-seed))
			(list seed (score (es-trial params seed sigma 1)) (score (es-trial params seed sigma -1))))
		'() 0 pairs))
	(es-step params trials sigma rate))
```

* `(es-trial params seed sigma sign) -> params`: the params moved by sigma
  times the noise of a seed, plus or minus. The noise is of the seed
  alone, `lib/math/random.inc`, so a node given the params and a seed makes
  the same trial as any other, and sends back only its score.
* `(es-step params trials sigma rate) -> params`: each trial `(seed plus
  minus)`, the scores of its two, the higher the better; the params moved
  toward those that scored higher, by the ranks of the scores, so one
  wild score does not run away with it.
* `(es-ranks scores)`, `(es-noise params seed)`: its parts.

The step is of a size by its rate whatever the scores, so too high a rate
never settles: tried on 20 numbers to be found, sigma 0.1 with rate 0.05
came 600 times closer in 200 steps of 8 pairs, rate 0.2 only 6 times.

## Tests

`tests/math/test_nn.lisp`: every gradient against the slope of its loss,
of `:cross_entropy` and `:mse`, the gradient of an error the loss's of the
same, a model kept and made again to the bit, and evolution strategies
finding numbers by their scores alone; `tests/gpu/test_nn_gpu.lisp`, the
GPU against the Lisp.
