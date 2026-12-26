# Voyage of Peril

## Introduction

Voyage of Peril is a graphics adventure game, for the ZX81, written by Norman Brooks and published as a type-in game in the August/September 1985 issue of [ZX Computing](https://worldofspectrum.org/archive/magazines/zx-computing/n/0/1985/8/0#48). In 1987, Gregory C. Harder updated the game to support high-resolution graphics, using the WRX graphics mode.

Gregory's version pushes the bounds of what is possible on the ZX81, requiring 32k of RAM and a modified RAM pack. It also takes nearly 13 minutes to load from tape.

By 1987, the ZX81 was a veteran micro and that, plus the complex hardware requirements, make me wonder how many people have actually ever played this game. 

Thankfully, today, we have the [Tynemouth Software Minstrel 3](https://blog.tynemouthsoftware.co.uk/2026/12/minstrel-3-roms.html), a ZX81 compatible with 32kB of RAM and support for various hi-resolution graphics modes, meaning it is possible once again to play this game on a real Z80 processor.

As I explain below, I have been able to load and play Harder's modified version on the Minstrel 3, though encountered a couple of hurdles on the way.

![Voyage of Peril on Minstrel 3](vop_in-game.jpg)

## The Game

The game is set, I assume, during the Golden Age of Piracy, in the early eighteenth century. You take the role of captain of a royal-navy sailing ship the HMS Bounty and need to sail the high seas in search of gold to bring home to the Queen, avoiding pirates, ocean storms, shipwreck, and mutiny, along the way. The reference to the Queen suggests this is set during the reign of Queen Anne of Great Britain (1702--1714).

The game is a turn-based graphic adventure. Each turn, you set your sails based on the topical wind and attempt to navigate across the on-screen map to ports, where you can trade, or unexplored bays in search of gold. In your way, you may find reefs, sand banks and ice bergs. Also, if you run out of provisions or accrue too much damage, you risk a mutiny or being shipwrecked.

## Loading the Game

You can download a digitised version of Gregory's modified Voyage of Peril from the [Spectrum Computing website](https://spectrumcomputing.co.uk/entry/32068/ZX81/Voyage_of_Peril). The game is provided as two ZX81 .P emulator files, which both need to be loaded to play the game.

Part 1 includes the main game code and playing instructions. I was able to convert this to a WAV file using the Castool utility from [MAME](https://docs.mamedev.org/tools/castool.html). I could then load that into the Minstrel 3, by connecting my PC audio out to the Ear socket on the Minstrel 3 using a mono jack cable (such as was supplied with the ZX81 or ZX Spectrum) and playing the WAV file from [Audacity](https://www.audacityteam.org/). It may take a little trial and error to get everything set up for reliable loading. See my notes on [loading tape images into the Minstrel 4th](https://github.com/markgbeckett/jupiter_ace/blob/master/utilities/loading_from_tape.md) for some guidance on doing this.

It takes 6 minutes 20 seconds to load and, once loaded, you will be presented with a short explanation of the hardware requirements. You enter `RUN` to start the game, at which point, you will be presented with several screens of instructions, before being asked to load the main game (which is Part 2).

It is Part 2 of the game that caused me many problems. I had followed the same process as for Part 1, using Castool to create a WAV version of the game, but was unable to load this into the Minstrel 3.

I was also unable to load the WAV file into the EightyOne emulator, making me think there was a problem with the conversion process. I tried several other conversion tools but was unable to create a usable WAV file.

In the end, I succeeded in loading Part 2 of the game with the following steps:

1. Having loaded part 1 of the program into the Minstrel 3, I started the [EightyOne emulator](https://sourceforge.net/projects/eightyone-sinclair-emulator/) on my PC.
2. I selected [Tools][Tape Manager] to start the tape manager and opened the P file for part 2 of the game (in my case, called `VOYAGE2.P`).
3. I turned off Turbo Load and Autoplay options, but enabled the Tape Sound option.
4. I then selected Load within the game on the Minstrel 3, and started playback from the Tape Manager.
5. After a little under 7 minutes, loading completed and the game started.

If you have a ZXpand, you can halve the loading time by loading Part 1 from the ZXpand SD card. However, for Part 1 to run correctly, you need to use the `x` option to disable the interface when loaded -- for example, enter `LOAD "VOYAGE.P;X"`. This means you will still have to load Part 2 via the Ear socket.

## Other Versions

Gregory Harder has produced several other versions of the game over the years, for which you can find donwloads on the [Sinclair ZX World](https://www.sinclairzxworld.com/viewtopic.php?p=62267) forum. In his post there, Gregory notes there is a bug in the WRX version, though I am yet to encounter it.
