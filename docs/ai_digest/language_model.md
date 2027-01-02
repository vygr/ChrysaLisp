# A Language Model Of Our Own

`lib/language/` runs a large language model on the GPU of this machine, by
kernels written in the system's own shader language,
`docs/ai_digest/shader_language.md`. Nothing but ChrysaLisp and the files the
model was given out in: no server, no library of another's. The Agent can have
its answers from it, `docs/apps/agent.md`, and so can any app.

It is of one make of model, and says so of any other: 35 billion weights of 8
bits, 36 GB of them on the GPU, so it is for a machine with 64 GB of memory that
its GPU shares. On an M4 Max it is loaded in 8.5 seconds, hears 1,000 to
1,150 tokens a second and says 76, and 100 to 160 with a drafter.

```vdu
(import "lib/language/talk.inc")
(defq talk (Talk "/a/folder/with/the/model"))
(. talk :load)
(. talk :ask (pmap :messages (list (pmap :role "user" :content "hi")))
	(lambda (event) (if event (print event))))
(. talk :close)
```

## The Files

* `weights.inc`: where each tensor is in the `.safetensors` files, and a layer
  of them put in a buffer of the GPU, `(weights-open)` `(weights-laid)`
  `(weights-load)`.

* `words.inc`: a text as tokens and back, `(Words folder)`.

* `model.inc`: `(Language folder)`, the kernels of each layer in their order,
  and what is kept from token to token.

* `shaders/`: the kernels. `sizes.inc` has the numbers they and the Lisp both go
  by.

* `talk.inc`: `(Talk folder)`, a talk laid out as the model was taught one is,
  heard, and its answer told as it comes, in the events a server of a model
  sends.

* `service/talker/`: the service `@Talker`, which holds the one model there is
  memory for.

## What It Is

A token goes through 40 layers as four streams of 2,048 numbers side by side.
Each half of a layer makes one of the four, as much of each number of each as a
small gate says, works on that, and adds its answer to each stream as much as
another gate says.

* Three layers in four have a **linear attention**. What each of its 32 heads
  knows is a matrix of 128 by 128, its keys by its values. A token lets go of
  some of it, puts what its key finds there right toward its own value, and asks
  its query of it. It is the same size however long the talk.

* The fourth has a **full attention**, which looks at the keys and values of the
  tokens before. Past 2,048 tokens it does not look at all of them: an index of
  its own, a key for each four tokens, picks the 512 groups that are most for
  the one that asks.

* After either come the **experts**: 256 small networks, of which the 8 most
  wanted are run, and one that always is. So of the 35 billion weights some 3
  billion are used for a token.

* The second layer is told of the **pieces of text** round the token, it and the
  one before, and the one before that, by a table of 20 GB. Sixteen rows of 128
  bytes of it are wanted a token, so it is never loaded: they are read from the
  file, a tenth of a millisecond.

## A Small Model That Guesses

A model of this make may be given out with a small one, a drafter, of five
layers and 400 MB. It is told what the big one was at after five of its layers,
and guesses what comes next. The big one then hears the guesses with the token
before them, all at once, which takes less than one after another, as its
weights are read the once for all of them. Each guess that is what the big one
would have said itself is kept, and at the first that is not the big one has its
own word for that place already. So a wrong guess costs time and is never a
wrong word.

```vdu
(. language :guess id 3)				; -> (num num num), after the token id
(. language :hear (cat (list id) guesses))
(. language :likely 0)					; what is likely after id, 1 after the first guess
(. language :only (list id first_guess))	; the rest were wrong
```

* **What was heard and is wrong is taken back**, `(:only)`. What a full
  attention keeps is by where a token is, and is written over. A linear one has
  mixed them all into what it keeps, so that is put by before each guess, had
  back, and told again of those that were right, from what each layer was given,
  which is kept for it: not the whole model again.

* **What the drafter is told matters more than how quick it is.** It is told
  what the four streams are after five of the layers, made one as the layer
  after each has them, by that layer's own mixer. Made one by the mixer at the
  model's end it still guesses, and seems to work, but on whole answers a round
  of seven gave 2.1 tokens of prose and 3.0 of code, where it now gives 2.7 and
  4.2. All of its guesses were those of its published source either way, as that
  had been fed the same: a check against another program is as good as what is
  given to both.

* **Seven guesses are made and only those it is sure of are heard**,
  `+talk_guesses` and `+talk_sure`: as many as are all right together three
  times in ten, as it sees it, which is worth about a tenth over any fixed
  number. Over nine tenths sure it was right nine times in ten or more, under a
  half two to six.

* **How much it gives goes by the text.** On an M4 Max whole answers, thought
  aloud first, go at 125 tokens a second of prose and 162 of code, where they
  are 76 with no drafter. Where it gives too little for a while the talk goes on
  without, `+talk_worth`, and tries again. That number is how many words by
  themselves a round costs, so it goes down as a round gets quicker: left at 1.9
  where 1.6 was true, it cost a tenth of the speed of prose.

* **It picks from the words that are used most** while all the last 32 tokens are
  of those, `+talk_common`: the first 98,304 of 248,320, which is so in nine
  rounds of ten, and then it reads two fifths of the matrix of words. In one
  round of forty of prose that costs it a guess it would have had right, and in
  the other texts tried never.

* **A tree of guesses was not worth it here.** Of three texts, at each of 260
  places what the drafter had first and second was set beside what came next. A
  second choice heard as well, in place of a last one of the line, gave 0 to 4
  tokens in a hundred more. Guessing what followed the last time these tokens
  were said, with no drafter, gave nothing over it.

* Its folder is the third argument of `(Language)` and `(Talk)`, or `draft/` in
  the model's own folder or beside it. With none there, or one that is not as
  these kernels have it, there are no guesses.

## What Made It Quick

* **A row is cut in parts.** A thread that goes through a row of 2,048 weights
  does it one after another, and waits for each, so a matrix of 256 rows took as
  long as one of 8,192. Each part of 256 has a thread of its own and who uses
  the answer adds the parts up, `+part`: 5 to 13 times as quick for one token.

* **What takes the same numbers is one matrix.** The query, key, value and gates
  of an attention are laid one after another in the buffer, so they are one
  kernel and not four.

* **A list of kernels is given at once**, `(gpu-batch)`. A token is some 1,100
  kernels, most of them small. Given one by one each took 18 microseconds,
  mostly of the giving; in a list it is 4, and the list is made once and used
  for every token after.

* **A column of a linear attention is in the registers of 32 threads,** of a few
  tokens, `shaders/delta.shader`. It has nothing to do with the others, so a
  thread once took one through all the tokens by itself, its 128 numbers in
  memory: 4,096 threads, where the GPU has room for ten times that, each waiting
  for what it had just written. Now 32 threads have four columns, 16 numbers
  each, and only sums go between them: 33 microseconds of four tokens are 15,
  and 54 of eight are 20. It is a run of numbers by turns, `(defturns)` of the
  shader language. The size that each stream is brought to is another, with the
  one turn, one step where it was two.

* **Tokens side by side are not a power of two apart.** What a product has as
  its lines were 2,048 numbers long, one right after the other, and eight such
  lines are in each other's way in the GPU's cache. With 16 numbers between them,
  `+gap`, the same product of the largest matrix went from 72 microseconds to 60
  by itself, and one of eight rows of 8,192 from 16 to 10. In the whole it is
  less, as not all that was waited for was that.

* **Of many it is 64 tokens at a time, as products**,
  `shaders/delta_block.shader`. What a token adds goes by what it finds, and
  that by what the one before added, so they were taken one after another. But a
  token only makes less of what is there and adds so much of its key, and how
  much its key meets those of the tokens before it is the same for all 128
  columns of a head. That is worked out first, for all the 64s at once, as a
  matrix. What is left is three products for each 64: what the keys and queries
  find in what is kept, what each token then adds, and what is found and kept
  after them. Of 512 tokens it was 113 milliseconds of 670 and the whole is 85
  quicker. 128 at a time is slower, as the matrix takes longer to work out than
  is saved.

* **Nothing is heard twice.** A talk that goes on is heard from where it was. It
  can not go back a token, as a linear attention knows of all of them together,
  so what it keeps, 66 MB, is put by after what it is told of itself and after
  each question, and had back for the longest that a talk begins with. The first
  of those is kept on disc too, `cache/language/`, as it is the same each time
  and 3,000 tokens long: the first answer comes in 1.9 seconds where it was 20.

* **A long talk is no slower.** The full attention looks at the 2,052 places the
  index picked and no others, `shaders/seen.shader`, and each group of tokens is
  held to the others in parts too. A token takes 20 milliseconds after 3,000
  tokens and after 16,000.

* **The pieces are read while the GPU is busy**, and the disk is told of them
  all first, `(pii-ahead)`: those of 512 tokens are 8,000 small reads all over
  20 GB, which an SSD brings side by side if it knows of them. One after another
  they were half of the time a new text took.

* **The disk is told of all that will be read.** A file stream asks the heap for
  4,096 bytes and uses the whole cell it is given, some 6,000, and it reads that
  many. Told of 4,096, one read in nine ran on into a page the disk had not been
  told of and waited for it: 112 milliseconds for 512 tokens, and now 10. It was
  found by which places in a page the slow reads began at.

* **A prompt is taken 1,024 tokens at once, as products of two matrices**,
  `(defproduct)` of the shader language, from 16 tokens up. 64 tokens by 32 rows
  are a block, whose bytes are unpacked once for all 64, in memory a group of
  128 threads shares, and each 32 of those multiply 16 of the tokens. With 32 of
  them to each there are no registers for it, and it is six times as slow.

* **The tokens that want an expert are had together**, `shaders/crowd.shader`:
  all that is wanted is put in the order of the experts, by counting, and an
  expert is a product by those that want it. Of 512 tokens some 16 want each,
  and 182 of a layer's 256 experts are wanted, 17 GB to be read for them all.
  That is half of what they cost, so the more tokens there are to a read the
  better: 4,096 tokens were heard at 1,074 a second by 512 at once, and are at
  1,151 by 1,024. The room it works in is 2 GB for that, and was 1. By 2,048 it
  was no more than a few in a hundred again, for 4. Smaller blocks, of 32 tokens and of 16, were fuller and
  slower, 131 and 172 milliseconds for 121, as an expert is read for each.

* **Few want most experts, so most of a block was idle.** Of 182 wanted 110 are
  by no more than 16 tokens, where a block has 64, and threads with none to do
  keep others that have off the GPU. Given more rows in place of them,
  `(beside)` of the shader language, the experts of 512 tokens are 180
  milliseconds, and were 219. With what the bytes stand for as 16 bit floats it
  was 167, and after 100 tokens another word came first: the likelihood of the
  first had gone down by 1.5. By 32 bits no score moves at all.

* **Eight queries of a token look at the same places.** They share a key, so
  what they find, `shaders/values.shader`, is the product of eight lines by
  the values of those 2,052 places, each of which is then read once for the
  eight: 0.9 milliseconds for 256 tokens, where it was 19. A text of 4,096
  tokens was heard at 600 a second, and is at 840.

* **What is good for many tokens is not for a few, till it is known why.** For
  one to four the same product made speaking a tenth slower, and for a while
  there were kernels of their own for few. It was one long wait where there had
  been many short ones side by side. With the places cut in parts of 512, added
  up after, and a place with no token given a score so low that nothing has to
  ask of it again, the one way does for all: level at four tokens, and a quarter
  off the whole attention at eight. Both are timed after any change to either.

* **Up to 32 tokens are taken eight at a time** by the GPU's own matrices,
  `shaders/product_few.shader`, a block of 8 rows by 512 of their bytes. With few
  the time is that of reading the bytes: 70 microseconds for the largest matrix
  of a layer, whether they are three or eight.

* **One or two are not,** as most of a matrix of eight would be for nobody: each
  row is added up as it is read, by 32 threads side by side along it, in 55
  microseconds where the matrices take 70. It is the same kernel, which asks how
  many there are. Of four tokens in a row, five in six of the experts wanted are
  wanted by one or two, so this is for the drafter's rounds as much as for a
  token by itself. With three or four to a row there are no registers for it,
  and it is half as slow again. Four threads to a row, one for each token, that
  pass its weights round, are no quicker than the matrices, and nor is what the
  tokens are kept in halves, so that they fit, but for the largest one.

* **An expert that several of a few tokens want is read the once**, by the first
  of them for all, `shaders/sharing.shader`: of eight tokens in a row only half
  of the experts they want are another. Who wants which is worked out the once,
  `shaders/pick_shares.shader`. Each thread had looked through the picks of all
  of them for it, and that was a tenth of the time of the experts.

* **The weights go from the memory to the registers and nowhere between.** This
  was a quarter of the time of a few tokens. The memory gives 510 GB a second and
  a product of eight tokens read at 320: each weight was unpacked into memory 32
  threads share, waited for, and had back into the matrices of 8 by 8 that Metal
  multiplies. But those matrices are in the registers, two numbers of each to a
  thread, so a thread can put there what it has just read itself. Which column
  is which does not matter if both matrices have it the same, so it is picked
  for each thread to have its 16 bytes in one read. Two things undid it on the
  way: eight steps in a loop, which pick from small arrays by a number, are
  twice as slow as the eight written out, and rows not cut in parts of 512 were
  as quick alone and a fifth slower in the real list, but for the matrix of
  words, which has rows enough. It is how `(defproduct)` is made for Apple's
  GPUs, so all that is one has it.

* **Where a thing is, is asked once.** The scale of each row was had by a
  function that worked out again which expert, which row and which buffer, and
  with them in the middle of the sums the second half of the experts was read at
  310 GB a second. Asked for the first two rows before the sums begin, the rest
  as far apart, it is 400. And a loop that goes round the once has to begin at a
  0 that is written in it: one that began at the thread's own place was left a
  loop by Metal, and a seventh slower.

* **A few rows, tokens or experts to a thread is slower,** each of them tried:
  fewer threads, each of which waits longer. So is half precision no quicker,
  nor to ask for more words before the first is used. A kernel is best tried by
  itself, in a chain of its like on matrices of the real size. To leave one out
  of the middle of the real list misleads, as what is round it then overlaps;
  what each adds is seen by taking them off the end.

* **The GPU is not to wait for Lisp.** How many tokens a round hears is known
  only as the guess is done, and the list of its kernels takes 2 milliseconds to
  make. So the GPU has the first layers of it at once, which are always the
  same, and the rest is made while it is at them.

* **A round waits for the GPU once.** To say that the GPU is done and give it
  more takes some 0.3 to 0.6 milliseconds, and a round of a guess, what was
  heard of it, what is likely and what is taken back had five such waits. What
  is to be read is now asked for behind the work it is the end of,
  `(gpu-read-ask)`, so there is the one wait for both. What is taken back, and
  put by for the next round, goes to the GPU behind the next guess, which has no
  use for it, and is done while that guess is looked at.

* **Each step of a list costs 1.7 microseconds,** tried in Metal
  itself: the GPU has the one over before the next begins, whether they share a
  pass or not. Two that need not wait for each other are 0.8. Nearly all of
  these must, so to give the GPU its work some other way would gain little, and
  a longer step in place of two small ones gains more.

* **Nor for the disk.** Each row of the table of pieces was in three places, its
  128 bytes, and 4 more of scales and of biases far from them. Those are 1.3 GB
  in all and are kept in memory, and the pieces of the token that is certain are
  asked for while the drafter guesses: 7 milliseconds of a round were 2. To tell
  the system of 200 places and then read them one after another is as quick as
  16 threads reading at once, 1.2 milliseconds, but a read of more than it was
  told of waits for the disk each time.

* **The next token's kernels are put in their list while the GPU is at this
  one**, as they are the same whatever it is, `(:next_made)`. The GPU waited for
  that, and goes slower for a while after each wait.

* **The most likely tokens are found by the GPU**, `shaders/best.shader`. Each
  number finds its own place by how many are more, so none waits for another,
  and nearly all stop at once, as they are less than the last of the best that
  each part has.

* **The tokens are filed by the experts they want**, `shaders/crowd.shader`, so
  that an expert is a product as well, of the tokens that want it. From 96
  tokens up, as with fewer hardly two want the same one.

* **What four numbers side by side can be read at once is.** The most of a row,
  and the values a query finds, went by one number after another, as did an
  answer added to four streams, its parts added up again for each. By fours, and
  added up the once, a full attention of four tokens is 250 microseconds and was
  362, and that step of it is 10 and was 81.

* **Time it as it is used.** The same list run again and again was quick in
  places it is not and slow in others: its numbers were soon none at all, its
  weights near at hand, its experts always the same. Real tokens, each step a
  command of its own, seen by the system's own tracer of the GPU,
  `xctrace record --template 'Metal System Trace'`, showed what took the time
  and when the GPU had nothing to do.

## Held To What It Should Be

The sums are those of the published source of the model. They were written out
once in another language, plainly and with no thought for speed, and each half
of each layer held to it: after 40 layers the numbers are the same to the fourth
place, and so are the words. The index was held to it with 3 groups to pick and
not 512, so that it had something to leave out in a short text. The tokens of
five files, source, prose and a page of many scripts, are those of the model's
own tokenizer, and a whole talk with a tool and its answer is laid out as its
own template has it.

And it was asked what a server of the same model was asked, each to take the
likeliest token every time. Two of four answers were the same to the byte. The
other two part at a token where the next best was behind by 0.14 and 0.20 of a
score near 40: the server works in floats of 16 bits, which there are 0.25
apart, and this in 32.

Two ways of doing the same sums agree to five parts in a hundred thousand, till
a token wants two experts, its eighth and its ninth, so nearly alike that the
last place of a float is between them. Then each way may take the other one, and
the numbers are a little different from there on. Which it takes says nothing of
either.

No machine is asked to have such a model to run the tests: `tests/lib/language/`
makes small ones of its own, and runs the kernels on the CPU.

## What It Does Not

* One make of model, of 8 bits. Another is refused by its `config.json`,
  `(model-wrong)`.

* It sees no pictures.

* A talk may be 32,768 tokens long, the second argument of `(Talk)`, 4.7 KB of
  the GPU's memory a token.

* There is one on a machine at a time, as two are more than its memory, and a
  Mac that runs out stands still. Who has it is noted, and a second is refused,
  by `(:load)` itself. The service looks for a server at the usual address too,
  `(Talk)` by itself does not.

## With Thanks

Splash, an inference engine for Apple silicon by Inco AI, runs models of this
make faster than we do, and its authors say in the open how:
<https://github.com/incoai/splash>, its `docs/internals.md` and
`docs/models.md`. Five things here are from reading those: how the drafter is
to be told of the layers, that a few rows at once are best done by the GPU's own
matrices, and with the weights kept in registers, that a linear attention can be
taken in blocks, and that the drafter can pick from a part of the words. None of
its code is used.
