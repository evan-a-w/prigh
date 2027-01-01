// Standalone, with PRIGH_BACKEND, SITE and PLAYWRIGHT_MODULE as in prigh_web.sh.
import {spawn} from "node:child_process";
import {once} from "node:events";
import {createServer} from "node:net";
import {mkdtemp, mkdir, rm} from "node:fs/promises";
import {join} from "node:path";
import {tmpdir} from "node:os";
import assert from "node:assert/strict";
const {PRIGH_BACKEND, SITE, PLAYWRIGHT_MODULE, SHOTS} = process.env;
const engine = process.argv[2] || "chromium";
const playwright = await import(PLAYWRIGHT_MODULE);
const home = await mkdtemp(join(tmpdir(),"artifact-test-"));
if (SHOTS) await mkdir(SHOTS,{recursive:true});
const socket = createServer();
socket.listen(0,"127.0.0.1");
await once(socket,"listening");
const port = socket.address().port;
socket.close();
await once(socket,"close");
const app = "http://127.0.0.1:"+port;
const origin = "http://localhost:"+port;
const server = spawn(PRIGH_BACKEND,["serve","-faux","-web","127.0.0.1:"+port,"-web-root",SITE,"-tokens","alice=a,bob=b","-cwd",home],{
  env:{PATH:process.env.PATH, HOME:home, PRIGH_HOME:home, PRIGH_APP_ORIGIN:app, PRIGH_ARTIFACT_ORIGIN:origin},
  stdio:["ignore","ignore","pipe"]
});
const closed = once(server,"exit");
let browser;
try {
  await new Promise((resolve,reject)=>{
    let log="";
    server.stderr.on("data",s=>{log+=s;if(log.includes("prigh-web on")) resolve();});
    closed.then(()=>reject(Error(log)));
    setTimeout(()=>reject(Error(log)),15000).unref();
  });
  browser = await playwright[engine].launch({headless:true});
  const api = async (token,action,rest={}) => {
    const response = await fetch(app+"/api/artifacts",{method:"POST",headers:{Origin:app,Authorization:"Bearer "+token,"Content-Type":"application/json"},body:JSON.stringify({action,...rest})});
    return response.json();
  };
  const file = (path,data) => ({path,data:Buffer.from(data).toString("base64")});
  const one = await api("a","publish",{title:"Weather station",files:[
    file("index.html",'<style>body{font:18px system-ui;padding:6%;color:#1b3344}strong{display:block;font-size:3rem}button{padding:1em}</style><h2>Sydney · Observatory Hill</h2><strong>24°C</strong><p><button>Convert to °F</button></p><script src="weather.js"></script>'),
    file("weather.js",'document.querySelector("button").onclick=()=>document.querySelector("strong").textContent="75°F"')
  ]});
  assert.ok(one.id,JSON.stringify(one));
  assert.equal(one.version,1);
  const id=one.id;
  assert.ok((await api("b","open",{id})).error);
  assert.ok((await api("b","share",{id,everyone:true})).error);
  assert.equal((await fetch(origin+"/")).status,404);
  assert.equal((await fetch(origin+"/api/artifacts")).status,404);
  const pdf = Buffer.from("%PDF-1.4\n\x00\xff\n%%EOF", "latin1");
  const doc = await api("a","publish",{title:"Sample PDF",files:[file("sample.pdf",pdf)]});
  const preview = await api("a","open",{id:doc.id});
  const resource = await fetch(preview.base+"sample.pdf");
  assert.equal(new URL(resource.url).origin,origin);
  assert.equal(resource.headers.get("content-type"),"application/pdf");
  assert.deepEqual(Buffer.from(await resource.arrayBuffer()),pdf);
  await api("a","delete",{id:doc.id});
  assert.equal((await fetch(preview.base+"sample.pdf")).status,404);
  const errors=[];
  for (const [width,height,pwa] of [[1280,800,false],[390,844,false],[320,640,false],...(engine==="chromium"?[[390,844,true]]:[])]) {
    const ctx = await browser.newContext({viewport:{width,height},hasTouch:width<500,isMobile:engine!=="firefox"&&width<500});
    const p = await ctx.newPage();
    p.setDefaultTimeout(15000);
    p.on("pageerror",e=>errors.push(e.message));
    const shot = async name => {if (SHOTS) await p.screenshot({path:join(SHOTS,engine+"-"+width+(pwa?"-pwa":"")+"-"+name+".png")});};
    if(pwa){
      await p.addInitScript(()=>{const mm=window.matchMedia.bind(window);window.matchMedia=q=>q==="(display-mode: standalone)"?mm("all"):mm(q);});
      await (await ctx.newCDPSession(p)).send("Emulation.setSafeAreaInsetsOverride",{insets:{top:47,bottom:34,left:0,right:0}});
    }
    try {
      await p.goto(one.url);
      await p.fill("#user","alice");
      await p.fill("#password","a");
      await p.click("#signin-form button[type=submit]");
      const library=p.locator(".artifact-library");
      const press=name=>library.getByRole("button",{name,exact:true}).click();
      const frame=library.frameLocator("iframe");
      await frame.getByText("Convert to °F").click();
      await frame.getByText("75°F").waitFor();
      assert.equal(await library.locator("iframe").getAttribute("sandbox"),"allow-scripts");
      assert.equal(await library.evaluate(n=>n.scrollWidth<=n.clientWidth),true);
      await shot("preview");
      if(width===1280){
        await press("Share");
        await library.getByLabel("Share with").fill("bob");
        await press("Save access");
        await library.getByText("Access updated").waitFor();
        const shared=await api("b","open",{id});
        assert.equal((await fetch(shared.base+"index.html")).status,200);
        assert.equal((await fetch(shared.base.replace(origin,app)+"index.html")).status,404);
        await api("a","share",{id,readers:[]});
        assert.equal((await fetch(shared.base+"index.html")).status,404);
        await press("New version");
        const chooser=p.waitForEvent("filechooser");
        await press("Choose files");
        await (await chooser).setFiles({name:"weather.txt",mimeType:"text/plain",buffer:Buffer.from("New forecast")});
        await press("Publish version");
        await frame.getByText("New forecast").waitFor();
        assert.equal((await api("a","open",{id})).item.version,2);
        await library.getByLabel("Version",{exact:true}).selectOption("v1");
        await frame.getByText("Convert to °F").waitFor();
      }
      await press("Back");
      await library.getByText("Weather station").waitFor();
      await shot("library");
      await press("New artifact");
      await shot("publish");
      await press("Close artifacts");
      if(width===1280) {
        await p.locator(".artifact-launch").click();
        await library.getByText("Weather station").waitFor();
      }
    } catch(e) {
      await shot("failed");
      throw e;
    } finally {await ctx.close();}
  }
  assert.deepEqual(errors,[]);
  assert.ok((await api("b","delete",{id})).error);
  await api("a","delete",{id});
  assert.ok((await api("a","open",{id})).error);
  console.log(engine,"artifact library, isolated preview, versioning, sharing and revocation passed");
} finally {
  await browser?.close();
  server.kill();
  await closed;
  await rm(home,{recursive:true,force:true});
}
