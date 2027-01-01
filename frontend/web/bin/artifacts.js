// Only this page talks to the authenticated API. File bytes always come from
// the isolated origin and the frame never receives the account credential.
(() => {
  const route = new URLSearchParams(location.search).get("artifact");
  const valid = s => /^[a-f0-9]{32}\/(latest|v[1-9]\d*)$/.test(s);
  if (route && valid(route)) sessionStorage.setItem("artifact-open", route);

  window.prighArtifacts = async (token, download) => {
    const endpoint = "/api/artifacts";
    const enabled = await fetch(endpoint, {cache:"no-store"}).then(r => r.json()).catch(() => null);
    if (!enabled?.enabled) return;
    document.documentElement.classList.add("has-artifacts");
    const api = async (action, args = {}) => {
      const result = await fetch(endpoint, {
        method: "POST", redirect:"error", credentials:"same-origin",
        headers: {"Content-Type":"application/json", Authorization:"Bearer " + token},
        body: JSON.stringify({action, ...args})
      });
      if (!result.ok) throw Error("Check your connection and sign in again.");
      const value = await result.json();
      if (value.error) throw Error(value.error);
      return value;
    };
    const el = (tag, cls, ...children) => {
      const node = document.createElement(tag);
      if (cls) node.className = cls;
      node.append(...children);
      return node;
    };
    const modal = el("dialog","artifact-library");
    modal.setAttribute("aria-label","Artifacts");
    const bar = el("header"), body = el("section"), note = el("div","art-notice");
    note.setAttribute("role","status");
    modal.append(bar,note,body);
    document.body.append(modal);
    let epoch = 0;
    modal.onkeydown = e => e.stopPropagation();
    modal.onclose = () => { epoch++; body.replaceChildren(); };
    const report = error => {note.textContent = error.message || "Couldn’t load this artifact. Try again.";};
    const run = f => Promise.resolve().then(f).catch(report);
    const button = (text, action, cls) => {
      const b = el("button",cls,text);
      b.type = "button";
      b.onclick = () => {
        b.disabled = true;
        run(action).finally(() => { b.disabled = false; });
      };
      return b;
    };
    const field = (title, input) => el("label","",el("span","",title),input);
    const input = (value = "", placeholder = "") => Object.assign(el("input"),{value,placeholder});
    const picker = (values, current, onchange) => {
      const node = el("select");
      for (const value of values) node.add(new Option(value,value));
      node.value = current;
      node.onchange = () => run(() => onchange(node.value));
      return node;
    };
    function page(title, back, actions = []) {
      if (!modal.open) modal.showModal();
      const close = button("×", () => modal.close(),"art-close");
      close.setAttribute("aria-label","Close artifacts");
      bar.replaceChildren(...(back ? [button("‹",back,"art-back")] : []),
        el("h2","",title),...actions,close);
      if (back) bar.firstChild.setAttribute("aria-label","Back");
      note.textContent = "";
      body.replaceChildren(el("p","art-empty","Loading…"));
      return ++epoch;
    }
    const size = n => n < 1024 ? n+" B" : n < 1048576 ? Math.ceil(n/1024)+" KB" : (n/1048576).toFixed(1)+" MB";
    const bytes = item => item.files.reduce((n,f) => n+f.bytes,0);
    let scope = "Mine";
    async function library() {
      const view = page("Artifacts", null, [button("New artifact",() => publish(),"art-primary")]);
      const {user,items} = await api("list");
      if (view !== epoch) return;
      const search = input("","Search artifacts");
      search.type = "search";
      search.setAttribute("aria-label","Search artifacts");
      const list = el("div","art-list");
      const tabs = ["Mine","Shared with me"].map(name => button(name,() => { scope=name; render(); }));
      body.replaceChildren(el("div","art-tools",...tabs,search),list);
      function render() {
        tabs.forEach(b => b.setAttribute("aria-pressed",String(b.textContent === scope)));
        const rows = items.filter(a => (a.owner === user) === (scope === "Mine") &&
          (a.title+" "+a.owner).toLowerCase().includes(search.value.toLowerCase()))
          .sort((a,b) => b.created-a.created);
        list.replaceChildren();
        for (const a of rows) {
          const row = button("",() => open(a.id),"art-row");
          const ext = a.entry.includes(".") ? a.entry.split(".").pop().toUpperCase().slice(0,6) : "FILE";
          row.append(el("span","art-file",ext),
            el("span","art-title",el("strong","",a.title),
              el("small","",a.owner+" · "+size(bytes(a))+" · "+new Date(a.created).toLocaleDateString())),
            el("span","art-version","v"+a.version), "›");
          list.append(row);
        }
        if (!rows.length) list.append(el("p","art-empty",search.value ? "No matches. Try another name." :
          scope === "Mine" ? "Create an artifact from a file or folder. Only you can see it until you share it." : "Artifacts shared with you will appear here."));
      }
      search.oninput = render;
      render();
    }
    function copy(url) {
      return navigator.clipboard.writeText(url).then(() => {note.textContent="Link copied";});
    }
    async function open(id, version="latest", path) {
      const view = page("Artifact",library);
      const {item:a,base} = await api("open",{id,version});
      if (view !== epoch) return;
      const own = Array.isArray(a.readers);
      const back = () => open(id,version,path);
      page(a.title,library,own ? [button("Share",() => share(a,back),"art-primary")] : []);
      const versions = ["latest",...Array.from({length:a.count},(_,i) => "v"+(a.count-i))];
      const select = picker(versions,version,v => open(id,v));
      select.setAttribute("aria-label","Version");
      select.options[0].text = "Latest · v"+a.count;
      const file = path || a.entry;
      const files = picker(a.files.map(f => f.path),file,p => open(id,version,p));
      files.setAttribute("aria-label","File");
      const url = base + file.split("/").map(encodeURIComponent).join("/");
      const save = Object.assign(el("a","","Download"),{href:url+"?download",referrerPolicy:"no-referrer"});
      const tools = el("div","art-tools",select,files,save);
      const preview = el("div","art-preview");
      const footer = el("footer","art-tools",button("Copy link",() => copy(version==="latest"?a.latest:a.url)));
      if (own) footer.append(button("New version",() => publish(a,back)),button("Delete",() => remove(a,back),"art-danger"));
      if (/\.(png|jpe?g|gif|webp|svg)$/i.test(file)) {
        preview.append(Object.assign(el("img"),{src:url,alt:file,referrerPolicy:"no-referrer"}));
      } else if (/\.(mp4|webm|mp3|ogg|wav)$/i.test(file)) {
        preview.append(Object.assign(el(/\.(mp4|webm)$/i.test(file)?"video":"audio"),{src:url,controls:true}));
      } else if (/\.(html?|pdf|css|js|mjs|txt|md|json|csv|ml|mli|c|h|py|sh|log)$/i.test(file)) {
        const frame = el("iframe");
        // The browser's PDF reader needs its built-in plugin.
        if (!/\.pdf$/i.test(file)) frame.setAttribute("sandbox",/\.html?$/i.test(file)?"allow-scripts":"");
        frame.referrerPolicy = "no-referrer";
        frame.title = file;
        frame.src = url;
        preview.append(frame);
        if (/\.pdf$/i.test(file)) footer.prepend(Object.assign(el("a","","Open PDF"),{href:url,target:"_blank",rel:"noopener noreferrer"}));
      } else preview.append(el("p","art-empty",file+" · "+size(a.files.find(f => f.path===file).bytes)));
      body.replaceChildren(tools,preview,footer);
    }
    function form(title,back,submit,action,danger=false) {
      page(title,back);
      const form = el("form","art-form");
      const save = el("button",danger?"art-danger":"art-primary",submit);
      form.onsubmit = event => {
        event.preventDefault();
        if (save.disabled) return;
        save.disabled = true;
        note.textContent = "";
        run(action).finally(() => {save.disabled=false;});
      };
      form.append(save);
      body.replaceChildren(form);
      return form;
    }
    function share(a,back) {
      const readers = input(a.readers.join(", "),"Account names, separated by commas");
      const all = Object.assign(el("input"),{type:"checkbox",checked:a.everyone});
      const f = form("Share "+a.title,back,"Save access",async () => {
        await api("share",{id:a.id,readers:readers.value.split(",").map(s=>s.trim()).filter(Boolean),everyone:all.checked});
        await back();
        note.textContent="Access updated";
      });
      f.prepend(el("p","","Access includes all past and future versions. Dependencies need their own access."),
        field("Share with",readers),el("label","art-check",all,"Everyone signed into Prigh"));
    }
    function remove(a,back) {
      const f = form("Delete artifact?",back,"Delete all versions",async () => {
        await api("delete",{id:a.id});
        await library();
      },true);
      f.prepend(el("p","","Delete “"+a.title+"” and all "+a.count+" versions? Shared links will stop working. This cannot be undone."));
    }
    const encode = file => new Promise((resolve,reject) => {
      const reader = new FileReader();
      reader.onload = () => resolve(reader.result.split(",")[1]);
      reader.onerror = () => reject(reader.error);
      reader.readAsDataURL(file);
    });
    function publish(a,back=library,initial) {
      let chosen = [];
      const title = input(a?.title || "","Artifact name");
      title.required = true;
      const entry = el("select");
      const deps = input(a?.deps.join(", ") || "","ID/v1, ID/latest");
      const summary = el("small","");
      const choose = files => {
        chosen = Array.from(files);
        const paths = chosen.map(f => f.webkitRelativePath?.split("/").slice(1).join("/") || f.name);
        entry.replaceChildren(...paths.map(p=>new Option(p,p)));
        if (paths.includes("index.html")) entry.value = "index.html";
        if (!title.value) title.value = chosen[0]?.webkitRelativePath?.split("/")[0] || chosen[0]?.name || "";
        summary.textContent = chosen.length+" files · "+size(chosen.reduce((n,f)=>n+f.size,0));
      };
      function upload(folder) {
        const u = Object.assign(el("input"),{type:"file",multiple:true,hidden:true});
        if (folder) u.setAttribute("webkitdirectory","");
        u.onchange = () => choose(u.files);
        return button(folder?"Choose folder":"Choose files",() => u.click());
      }
      const f = form(a?"New version":"New artifact",back,a?"Publish version":"Create artifact",async () => {
        if (!chosen.length || chosen.length>128 || chosen.reduce((n,f)=>n+f.size,0)>16777216)
          throw Error("Choose 1–128 files up to 16 MiB total.");
        const files = await Promise.all(chosen.map(async (file,i)=>({path:entry.options[i].value,data:await encode(file)})));
        const result = await api("publish",{id:a?.id,title:title.value,entry:entry.value,files,deps:deps.value.split(",").map(s=>s.trim()).filter(Boolean)});
        scope = "Mine";
        await open(result.id);
      });
      const extras = el("details","",el("summary","","Dependencies"),field("Artifact versions",deps));
      f.prepend(a?el("p","","Upload a complete snapshot of “"+a.title+"”. Everyone with access will see the new version."):field("Name",title),
        el("div","art-choose",upload(false),upload(true)),summary,field("Entry file",entry),extras);
      if (initial) choose([initial]);
    }
    async function promote(path) {
      const view = page("Create artifact",library);
      const value = await new Promise(resolve => download(path,json => resolve(JSON.parse(json))));
      if (!value.url) throw Error(value.error || "Reconnect the session host and try again.");
      const response = await fetch(value.url,{redirect:"error"});
      if (!response.ok || Number(response.headers.get("content-length"))>16777216) throw Error("Choose a file up to 16 MiB on a connected host.");
      const blob = await response.blob();
      if (view===epoch) publish(null,library,new File([blob],value.name,{type:blob.type}));
    }
    document.addEventListener("click",event => {
      if (event.target.closest(".artifact-launch")) run(library);
      const source = event.target.closest(".artifact-promote");
      if (source) run(() => promote(source.dataset.artifactPath));
      const image = event.target.closest(".artifact-image");
      if (image) run(async () => {
        const src = image.previousElementSibling.querySelector("img").src;
        if (!src.startsWith("data:image/")) throw Error("Choose an attached image.");
        const blob = await (await fetch(src)).blob();
        publish(null,library,new File([blob],"image."+blob.type.split("/")[1],{type:blob.type}));
      });
    });
    const pending = sessionStorage.getItem("artifact-open");
    sessionStorage.removeItem("artifact-open");
    if (valid(pending)) run(() => open(...pending.split("/")));
  };
})();
