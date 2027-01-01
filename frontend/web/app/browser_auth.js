// The password never enters the saved-account path. A redirect (including a
// proxy sign-in page) must never carry a password or grant to another origin.
//Provides: prigh_browser_auth
function prigh_browser_auth(backend, finish, signedIn, legacy, failed) {
  function request(path, data) {
    var options = { mode: "same-origin", redirect: "error", cache: "no-store" };
    if (data) {
      options.method = "POST";
      options.headers = { "Content-Type": "application/json" };
      options.body = JSON.stringify(data);
    }
    return fetch("/auth/" + path, options).then(function (response) {
      return response.json().then(function (reply) {
        if (response.ok && reply && !reply.error) return reply;
        throw new Error();
      });
    });
  }
  function accept(reply) {
    if (typeof reply.user !== "string" || !reply.user ||
        typeof reply.token !== "string" || !reply.token) throw new Error();
    signedIn(reply.user, reply.token);
  }
  if (finish) {
    request("authentik/finish", {}).then(accept).catch(function () { failed(); });
    return;
  }
  var form = document.getElementById("signin-form");
  var heading = form.querySelector("h1");
  var originalHeading = heading.textContent;
  var user = form.elements.user, password = form.elements.password;
  var address = form.elements.backend;
  var submit = form.querySelector('[type="submit"]');
  var error = form.querySelector(".signin-error");
  var oidc = form.querySelector("#authentik");
  var signup = form.querySelector("#signup");
  var name = form.elements.register;
  var registering = false, busy = false, config = {};
  function update() {
    var local = address.value.trim() === backend;
    oidc.hidden = !local || config.authentik !== true || registering;
    signup.hidden = !local || config.signup !== true || config.password !== true;
    name.parentNode.hidden = !registering;
    name.required = registering;
    user.type = registering ? "email" : "text";
    user.required = registering;
    password.required = registering;
    password.autocomplete = registering ? "new-password" : "current-password";
    address.parentNode.hidden = registering;
    signup.textContent = registering ? "Back to sign in" : "Create an account";
    submit.textContent = busy ? "Please wait…" : registering ? "Create account" : "Sign in";
    submit.disabled = signup.disabled = oidc.disabled = busy;
  }
  function showError(message) {
    busy = false;
    error.classList.remove("notice");
    error.textContent = message;
    update();
  }
  address.oninput = update;
  signup.onclick = function () {
    registering = !registering;
    password.value = user.value = name.value = "";
    error.textContent = "";
    form.querySelector("#identifier").textContent = registering ? "Email" : "Email or username";
    heading.textContent = registering ? "Create an account" : originalHeading;
    update();
    (registering ? name : user).focus();
  };
  oidc.onclick = function () {
    if (address.value.trim() === backend) window.location.assign("/auth/authentik/start");
  };
  update();
  var ready = request("config").then(function (reply) {
    config = reply;
    update();
  }, function () {});
  form.onsubmit = function (event) {
    event.preventDefault();
    if (busy) return;
    var email = user.value.trim();
    if (!registering && email.indexOf("@") < 0) {
      legacy();
      return;
    }
    if (address.value.trim() !== backend) {
      showError("Open the backend’s own web page to sign in with email.");
      return;
    }
    var data = { email: email, password: password.value };
    if (registering) data.user = name.value.trim();
    busy = true;
    update();
    ready.then(function () {
      if (config.password !== true || (registering && config.signup !== true)) {
        showError("Email sign-in is unavailable. Try a username or contact your administrator.");
        return;
      }
      request(registering ? "register" : "password", data).then(function (reply) {
        if (form.isConnected) accept(reply);
      }).catch(function () {
        password.value = "";
        showError(registering
          ? "Couldn’t create an account. Check your username, email and password or contact your administrator."
          : "Couldn’t sign in. Check your email and password or ask your administrator for a reset.");
      });
    });
  };
}
