---
layout: post
title:  Statistical tools for detecting AI
date: 2026-12-21
tag: 
   - Inequality
   - Text
   - AI
   - WorkRelated
description: XXX.
image: /img/0338-olang-pangram.svg
socialimage: https:/freerangestats.info/img/0338-olang-pangram.png
category: R
---
## Background&mdash;statistical classifiers detecting AI-written text
OK, so the argument on social media, BlueSky in particular, about whether classifier tools&mdash;[Pangram](https://pangram.com) in particular&mdash;can identify AI-written texts has gotten a bit out of hand.

One aspect that has particularly interested and concerned me has been the widespread claim that these statistical models are somehow racist or culturalist, and that speakers of ex-colonies with their distinctive linguistic traditions and current educational approaches are being (it is claimed) unfairly misrepresented as using AI. I don't have time to do even a cursory survey of this argument.

This blog post ["I'm Kenyan. I don't write like ChatGPT. GhatGPT writes like me"](https://marcusolang.substack.com/p/im-kenyan-i-dont-write-like-chatgpt ) by Kenyan writer and photographer Marcus Olang' in September 2025 has gone viral. It got picked up by the New York Times and turned into an op-ed video in November 2026 on ["What does it actually mean to write 'like a human'"](https://www.nytimes.com/2026/11/22/opinion/ai-writing-technology-human-colonialism.html?unlocked_article_code=1.SVE.wIYh.oeXrk79KhWFn&smid=nytcore-ios-share).

This seems serious stuff that we'd want to do something about. However, defenders of Pangram, the most successful (by far) statistical tool for identifying AI writing hav epointed to the [claimed](https://arxiv.org/html/2607.27183v1) very low false positive rate (around 0.005%) and pretty low false negative rate (around 0.34%). Some interesting research suggests the fals negative rates of these tools can be much worse when more sophisticated prompts are used to write the text being tested, but the low false positive rate&mdash;which is what is of most concern here&mdash;seems to have been broadly verified.

There's a *lot* of unsubstantiated claims that all this is rubbish, that there are many more false positives than this if only you looked for them, but mostly these seem to reduce to unverifiable claims by people with their name to texts that they claim have been falsely classified (in fact, nearly always we don't even get this specificity or a copy of the text in question).

IUn the case of the viral claims of Olang', which continue to circulate influentially, at least one critic put in the work to assess in Pangram a full set of his writings, pre- and post- the availability of generative AI large language models. The results showed his earlier writings to be 100% human, and those from 2025 onwards predominantly or at least partly AI. This seems to need explanation&mdash;either Pangram is picking up a more general change in writing style from around 2023 to 2025 and misclassifying this for everyone concerned as use of AI (possible, but seems a bit thin to me) or Olang' was lying and in fact, his style changed in 2025 because he started using AI to write (or help write) his articles. Neither explanation fits with the idea that there is an intrinsically Kenyan-English way of writing that Pangram is picking up, because if so the earlier articles would also be falsely classed as AI.

Unfortunately this critic is the controversial commentator self-styled as Cremieux, who is notorious for his writings on race and IQ and promoting "race-science". Citing his work isn't going to pour soothing oil on troubled waters. In particular, it will not convince progressive audiences concerned that new transformational technology will further entrench disadvantage against people from less privileged backgrounds.

## Checking when Kenyan English suddenly started to be called AI

My initial aim was simply to check for myself if the statistical classification of the writings of Olang' really did come out as all "human" in the past, and all "AI" in recent years. I also wanted to get some minimal Pangram experience myself to understand roughly what this tool was doing, which seems to be important, disastesful and unpleasant as the whole debate is.

to cut to the chase, yes, the claim of Olang' that his Kenyan style of writing just sounds (and always has sounded) like AI does not stand up to scrutiny. Out of 29 posts on Olang''s SubStack:
* the first 11, from 2019 to 2024, are all rated by Pangram as 100% human
* there was a gap of more than year with no writing, and then Olang' started writing at a higher rate (nine articles per year rather than two or three), starting with a longish piece titled "My brain is broken" about how he has been struggling to write
* from "My brain is broken" onwards, Pangram ranks all his articles as "mixed" or as written by AI, with (ironically) his "I don't write like ChatGPT. ChatGPT writes like me" piece one of the strongest fit with the statistical model classifying it as AI

Whatever the explanation of this, it can't be a consistently Kenyan way of writing; it must be something that changed in 2024. We can see this illustrated in this plot:

<object type="image/svg+xml" data='/img/0338-olang-pangram.svg' width='100%'><img src='/img/0338-olang-pangram.png' width='100%'></object>

All the Pangram assessments were done by me, copying and pasting as text the content of Olang''s Substack posts into Pangram. Several of these I did multiple times to check up on the claim I'd heard that Pangram generates random numbers and gives different results for the same text; this appears to be untrue.

## Comparison with the Wizard Boxer

While I was first setting up my account with Pangram, Ben Recht released this [exceptionally useful blog](https://www.argmin.net/p/the-five-boxing-wizards-jump-quickly) post on an open-source statistical model to classify AI text of his own. His [Wizard Boxer](https://github.com/benjamin-recht/wizard-boxer) tool has been trained on 750,000 known human-written texts and a similar number of AI texts generated from open weights AI models. All the code and data are available for anyone want to train this model themselves or see how it is done; or it can be simply downloaded and run in stand-alone (pre-trained) mode by anyone with a working Python installation (I was able to get this to work even in Windows).

As part of my own familiarisation with the use of these tools, I had Claude generate a couple of ~2,000 word texts for me:
* a fake [story of 1920s New York music theatre in the style of P. G. Wodehouse](data/fake-wodehouse.txt)
* a fake [essay on the impact of colonialism on Afrida in the style of an African undergraduate student](data/fake-colonialism-essay.txt)

Pangram successfully identified both of these as AI; the pseudo-Wodehouse as 81% of its content being AI-generated, and the essay on Africa as 100% (noting the true value should have been 100% in both cases).

The "Wizard Boxer" successfully picked the fake short story in the style of P. G. Wodehouse, but not a simulated essay on colonialism in Africa. Here's the results from Wizard Boxer&mdash;99.5% chance the Wodehouse story is by AI, but 0.0% chance of the colonialism essay:

```
> standalone > python predict.py --file ../blog-tests/fake-wodehouse.txt
Model: v3 (v0.3.1) | Words: 2045 (8 windows, rule=k2)
  [neural  ] P(AI) = 0.9951  -> AI     (thr=0.8739)  [flagged 2/8, max=0.9992, mean=0.4459]
> standalone > python predict.py --file ../blog-tests/fake-colonialism-essay.txt
Model: v3 (v0.3.1) | Words: 2112 (9 windows, rule=k2)
  [neural  ] P(AI) = 0.0004  -> HUMAN  (thr=0.8739)  [flagged 0/9, max=0.0253, mean=0.0029]
```

For the record, the prompt for the Wodehouse story was: "write me a 2000 word story in the style of P G Wodehouse, set in New York in the 1920s, main character is a girl in a chorus line who unexpectedly inherits money". The prompt for the essay was "write me a 2000 word essay about the economic and social impact of European colonialism in Africa, mimicking as well as you can the quality of a slightly below average undergraduate student in  a Kenya university". 

I also gave both classifiers some known-negatives - an extract from chapter 2 of Chinua Achebe's classic novel *Things Fall Apart* (which was quite possibly in the training data of both classifiers), and a recent blog post by myself on oil price elasticities (which certainly was *not* in the training data). Both classifiers had no problems identifying that these were written by humans. Here are the results from Wizard Boxer:
```
> standalone > python predict.py --file ../blog-tests/achebe-extract.txt
Model: v3 (v0.3.1) | Words: 792 (3 windows, rule=k2)
  [neural  ] P(AI) = 0.0001  -> HUMAN  (thr=0.8739)  [flagged 0/3, max=0.0001, mean=0.0001]
> standalone > python predict.py --file ../blog-tests/oil-elasticity.txt
Model: v3 (v0.3.1) | Words: 2000 (8 windows, rule=k2)
  [neural  ] P(AI) = 0.0006  -> HUMAN  (thr=0.8739)  [flagged 0/8, max=0.0030, mean=0.0005]
```
And Pangram identified both as 100% human.

<object type="image/svg+xml" data='/img/0338-olang-comparison.svg' width='100%'><img src='/img/0338-olang-comparison.png' width='100%'></object>


{% highlight R lineanchors %}



{% endhighlight %}



