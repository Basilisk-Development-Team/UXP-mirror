/* Any copyright is dedicated to the Public Domain.
   http://creativecommons.org/publicdomain/zero/1.0/ */

// Browser code may set a cookie without a channel, and a channel doesn't always
// have a load info.

"use strict";

Cu.import("resource://gre/modules/Services.jsm");

const cookies = Cc["@mozilla.org/cookieService;1"]
                  .getService(Ci.nsICookieService);
const uri = Services.io.newURI("http://example.com/", null, null);

function setCookies(channel) {
  Services.cookies.removeAll();
  cookies.setCookieString(uri, null, "script=1", channel);
  cookies.setCookieStringFromHttp(uri, null, null, "http=2; HttpOnly", null,
                                  channel);
}

function check(script, http) {
  do_check_eq(cookies.getCookieString(uri, null), script);
  do_check_eq(cookies.getCookieStringFromHttp(uri, null, null), http);
}

function run_test() {
  do_register_cleanup(() => {
    Services.prefs.clearUserPref("network.cookie.cookieBehavior");
    Services.cookies.removeAll();
  });
  Services.prefs.setIntPref("network.cookie.cookieBehavior",
                            Ci.nsICookieService.BEHAVIOR_ACCEPT);

  setCookies(null);
  check("script=1", "script=1; http=2");

  // This channel belongs to the site itself, but nothing is known about what
  // started it.
  let channel = Services.io.newChannelFromURIWithLoadInfo(uri, null);
  do_check_eq(channel.loadInfo, null);
  channel.QueryInterface(Ci.nsIHttpChannelInternal)
         .forceAllowThirdPartyCookie = true;
  setCookies(channel);
  check("script=1", "script=1; http=2");

  // Without a channel, the cookie counts as a third-party cookie.
  Services.prefs.setIntPref("network.cookie.cookieBehavior",
                            Ci.nsICookieService.BEHAVIOR_REJECT_FOREIGN);
  setCookies(null);
  do_check_false(Services.cookies.enumerator.hasMoreElements());
  setCookies(channel);
  do_check_true(Services.cookies.enumerator.hasMoreElements());
}
