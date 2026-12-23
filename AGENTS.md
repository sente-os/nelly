# AGENTS.md

Nelly is in OCaml: a Mastodon client for Haiku, on guitype.

## Commands

```sh
make setup    # once
make test
make lint
```

They run on any system.

## Layout

```
mastodon/  what a server says and is asked, without the network: posts,
           accounts and notifications read from its JSON, the calls of its API,
           and the text of a post read from its HTML
client/    one account's connection: calls, pages, uploads, the stream of what
           happens, and signing in and making an account through the browser
kept/      what is kept between runs, which the windows and the server both
           read: who is signed in, and the person's preferences
screens/   its windows: the columns and their pages, the composer, the
           pictures, and the welcome; given the web, the clocks and the folders
server/    what runs while the windows are closed: it notifies, and counts what
           is new on the item in Deskbar
about/     its version, and what About says
bin/       the programs: Nelly, the windows; nelly_server, the server
test/      tests: test_screens.ml uses the windows with no display, and a
           Mastodon that is a table; test_server.ml the server
package/   its package's recipe, for air/OS and Haiku, and NellyDeskbar.cpp,
           the item, an add-on Deskbar loads
```

## Rules

- What a server sends is anyone's, and none of it may stop the program: a post
  that cannot be read is left out of its page, and a picture is checked before
  the system reads it (`mastodon/png.ml`).
- The token is sent to the account's own server alone, so the address of a next
  page gives only its path. It is never logged, and its file is the person's
  alone to read.
- An account is made, as it is signed in to, on the server's own page in the
  browser: Mastodon 5 has it in the same page as its leave (`prompt=create`),
  and an older one has a page of its own, after which the person signs in. No
  form of Nelly's asks for a password, and the API's call that makes an account
  is deprecated.
- Nobody but the person's server is asked anything, but for joinmastodon.org's
  list of servers and their pictures, and that only when they go to sign in or
  to make an account.
- The sidebar's column is the first; each other says in a menu what it shows,
  and has its own pages and Back. Three at most: a fourth is wider than a
  screen of 1,280 points, and guitype does not say how wide a screen is.
- Closing the window quits Nelly. What goes on after is its server's, a program
  of its own, and it runs only while somebody is signed in and *Show in Deskbar*
  is marked. The windows tell it what changed by a message (`server/watch.ml`),
  and it alone notifies while it runs. The count reaches the item as an
  attribute of the settings folder.
- It looks as Bento and Games do: what is chosen among is white cards on the
  panel (`screens/card.ml`), three across at most, with a sidebar beside them
  and the search at the right of the bar; what is chosen has a page with its
  picture across the top.
- Its artwork is its own: the country the windows open on (`screens/scene.ml`),
  drawn by Nelly in the colours of its icon, stands wherever a picture is
  missing, and the icon wherever a list is empty. Mastodon's logo and mascots
  are its owner's, and none is in Nelly; a server's picture is the server's.
- What is read never moves by itself: new posts wait behind a button.
- A change the person makes to a post shows at once, in every list, and is
  taken back with the reason if the server refuses it (`screens/posts.ml`).
- A timeline is one canvas that draws the rows that are seen
  (`screens/timeline.ml`): a list of controls for each post is slow to scroll.
