{-# LANGUAGE QuasiQuotes #-}

-- | The rows that say why a calendar a reader subscribed to cannot be
-- shown: gone, no longer a calendar, in an encrypted space this browser
-- cannot open yet, or in one that asks each time it is opened. The start
-- page's "Today" ("Wiki.App.Plugin.Calendar.Brief") and the calendar's
-- settings ("Wiki.App.Plugin.Calendar.Settings") draw the same rows, with
-- the same words, from what the host's list answers ('Unreached').
module Wiki.App.Plugin.Calendar.Rows
  ( unlistedOf
  , unlistedRow
  )
where

import Halogen.HTML qualified as HH
import Halogen.TH (hh)
import Protolude
import Wiki.App.Plugin (Link, LinkClick, Unreached (..), attr, linkProps)
import Wiki.App.Plugin.Calendar.Brief.Machine qualified as M
import Wiki.Core.Id (PageId)

-- | Why the host gave no calendar, as the brief's machine knows it.
unlistedOf :: Unreached -> M.Unlisted
unlistedOf = \case
  Gone -> M.Gone
  NotOwnKind title -> M.NotCalendar title
  Gated -> M.Gated
  KeyNeeded why -> M.Locked why
  Unlisted why -> M.Failed why

-- | The row of a calendar that cannot be shown, by why: for one gone or no
-- longer a calendar, the words and "Unsubscribe" (busy while @busy@); for
-- an encrypted one, the words and a link to the calendar's permanent
-- address; for one whose list failed, nothing (the failure is said
-- elsewhere, with "Try again").
unlistedRow :: (PageId -> Link) -> Bool -> (PageId -> action) -> (Link -> LinkClick -> action) -> PageId -> M.Unlisted -> HH.HTML w action
unlistedRow permanent busy unsubscribing followed p = \case
  M.Gone -> gone "A calendar you subscribed to is gone, or no longer one you may read."
  M.NotCalendar title -> gone ("“" <> title <> "” is no longer a calendar.")
  M.Locked _ ->
    let opening = permanent p
     in [hh|<p class="start-brief-locked">An encrypted calendar: <a {{ linkProps opening (followed opening) }}>open it</a> to read it here.</p>|]
  -- A space that asks each time it is opened is never opened from here:
  -- its entries are on the calendar's own page.
  M.Gated ->
    let opening = permanent p
     in [hh|<p class="start-brief-locked">An encrypted calendar that asks for your passkey or password each time: its entries are shown on <a {{ linkProps opening (followed opening) }}>its own page</a>.</p>|]
  M.Failed _ -> HH.text ""
  where
    gone what =
      [hh|
        <p class="start-brief-gone">
          {{ what }}
          <button type="button" class="start-brief-unsubscribe" {{ [attr "aria-busy" "true" | busy] }} {{ [attr "aria-disabled" "true" | busy] }} onClick={{ const (unsubscribing p) }}>Unsubscribe</button>
        </p>
      |]
