/* Browser entry point for the owned test-event-production-browser.py fixture. */
const assert=require('node:assert/strict'),fs=require('node:fs'),path=require('node:path'),http=require('node:http');
const {chromium}=require('playwright');
const cfg=JSON.parse(fs.readFileSync(0,'utf8')),api=new URL(cfg.origin);
assert.equal(api.hostname,'127.0.0.1');assert.equal(api.protocol,'http:');
const checks=[];
(async()=>{
  const server=http.createServer((req,res)=>{
    const url=new URL(req.url,'http://localhost');
    let file=path.resolve(cfg.dist,'.'+decodeURIComponent(url.pathname));
    if(!file.startsWith(cfg.dist+'/')||!fs.existsSync(file)||!fs.statSync(file).isFile())file=path.join(cfg.dist,'index.html');
    const mime={'.js':'application/javascript','.html':'text/html','.css':'text/css','.svg':'image/svg+xml','.png':'image/png','.jpg':'image/jpeg','.woff2':'font/woff2','.json':'application/json'};
    res.setHeader('Content-Type',mime[path.extname(file)]||'application/octet-stream');fs.createReadStream(file).pipe(res);
  });
  await new Promise(resolve=>server.listen(cfg.uiPort,'127.0.0.1',resolve));const origin='http://127.0.0.1:'+server.address().port;
  let browser;
  const contexts=[];
  try{
    browser=await chromium.launch({channel:process.env.TDF_BROWSER_CHANNEL||undefined,headless:true});
    async function persona(role,width=1200){
      const ctx=await browser.newContext({viewport:{width,height:840},locale:'es-EC',serviceWorkers:'block'});contexts.push(ctx);
      await ctx.route('**/*',async route=>{
        const req=route.request(),url=new URL(req.url());
        if(url.origin!==origin)return route.abort();
        if(!['xhr','fetch'].includes(req.resourceType()))return route.continue();
        const res=await route.fetch({url:cfg.origin+url.pathname+url.search,maxRedirects:0});
        return route.fulfill({response:res});
      });
      const page=await ctx.newPage();page.setDefaultTimeout(10000);
      page.on('response',r=>{if(r.status()>=400&&r.url().includes('/contests/'))console.log(role,r.status(),new URL(r.url()).pathname);});
      await page.goto(origin+'/login?redirect='+encodeURIComponent('/concursos/spacetrip-2027'));
      const user=page.locator('input[autocomplete=username]').first();
      await user.fill(role+'@studio.example.test');await page.locator('input[autocomplete=current-password]').first().fill('Rehearsal-studio-34217');
      const auth=page.waitForResponse(r=>r.request().method()==='POST' && new URL(r.url()).pathname==='/login');
      await user.locator('xpath=ancestor::form').locator('button[type=submit]').click();
      const response=await auth;assert.equal(response.status(),200,'login status '+response.status()+': '+(response.status()!==200?(await response.text()).slice(0,160):''));
      await page.waitForURL('**/concursos/spacetrip-2027*',{timeout:25000,waitUntil:'domcontentloaded'}).catch(async err=>{console.error('login landed on',new URL(page.url()).pathname,await page.locator('[role=alert]').allTextContents());throw err;});return page;
    }
    async function pane(page,title){
      const summary=page.locator('summary').filter({hasText:title}).first();
      const node=summary.locator('..');if(!await node.evaluate(el=>el.open))await summary.click();return node;
    }
    async function submit(page,scope,label,op){
      const pending=page.waitForResponse(r=>new URL(r.url()).pathname.endsWith('/'+op)&&r.request().method()==='POST');
      await scope.getByRole('button',{name:label,exact:true}).click();
      const res=await pending;assert.equal(res.status(),200,(await res.text()).slice(0,300));
      await page.getByRole('status').filter({hasText:'Cambios guardados'}).first().waitFor();
    }
    const director=await persona('direction');
    await director.getByRole('heading',{name:'Producción de SpaceTrip',exact:true}).waitFor();
    const roles=await pane(director,'Acceso del equipo');
    for(const role of ['finance','production','jury']){
      await roles.getByLabel('ID de cuenta TDF').fill(String(cfg.users[role]));await roles.locator('select').selectOption(role);
      await submit(director,roles,'Guardar acceso','studio-grant');
    }
    checks.push('Director granted three different scoped roles through the actual UI');
    const prod=await persona('production'),capacity=await pane(prod,'Aforo y personal');
    await capacity.getByLabel('Aforo total').fill('480');await capacity.getByLabel('Precio de escenario',{exact:false}).fill('2000');
    await submit(prod,capacity,'Actualizar aforo','studio-capacity');await prod.getByText(/410 cupos vendibles/).waitFor();
    const budget=await pane(prod,'Presupuesto y simulación');await budget.getByLabel('Código del rubro').fill('test-pa');
    await budget.getByLabel('Nombre del rubro').fill('Sonido sintético');await budget.getByLabel('Cantidad',{exact:true}).fill('2');
    await budget.getByLabel('Precio unitario',{exact:false}).fill('2500');await submit(prod,budget,'Guardar rubro','studio-budget');
    checks.push('Production changed canonical sellable capacity and unit-priced expense');
    const finance=await persona('finance'),fund=await pane(finance,'Auspicios y conciliación');
    await fund.getByLabel('Nombre de la marca').fill('Marca de ensayo');await fund.getByLabel('Efectivo propuesto',{exact:false}).fill('10000');
    await submit(finance,fund,'Guardar propuesta','studio-sponsor');
    const sponsor=(await fund.locator('li').first().innerText()).match(/#(\d+)/)[1];
    await fund.getByLabel('Número de auspicio',{exact:true}).fill(sponsor);
    await fund.getByLabel('Contrato firmado').setInputFiles({name:'synthetic-contract.txt',mimeType:'text/plain',buffer:Buffer.from('Synthetic agreement, no commercial effects.')});
    await submit(finance,fund,'Registrar contrato','studio-sign');
    await fund.getByLabel('Auspicio que recibe el abono').fill(sponsor);await fund.getByLabel('Referencia única del abono').fill('synthetic-1');
    await fund.getByLabel('Importe acreditado',{exact:false}).fill('2500');
    await submit(finance,fund,'Conciliar abono','studio-credit');await submit(finance,fund,'Conciliar abono','studio-credit');
    const download=finance.waitForEvent('download');await fund.getByRole('button',{name:'Descargar contrato'}).click();
    const artifact=await download;assert.equal(fs.readFileSync(await artifact.path(),'utf8'),'Synthetic agreement, no commercial effects.');
    checks.push('Finance proposed, signed, downloaded and credited a contract; retried the same bank reference');
    const juror=await persona('jury',390);await juror.getByRole('heading',{name:'Producción de SpaceTrip'}).waitFor();
    assert.equal(await juror.getByText('Auspicios y conciliación',{exact:true}).count(),0);
    const fan=await persona('fan',390);await fan.getByRole('heading',{name:'Edición en preparación'}).waitFor();
    assert.equal(await fan.getByRole('heading',{name:'Producción de SpaceTrip'}).count(),0);
    checks.push('Juror has no finance panel, ordinary fan sees public draft; mobile width 390');
    if(cfg.kit){
      const imp=await pane(director,'Importar kit de producción');
      await imp.locator('input[type=file]').setInputFiles(cfg.kit);
      await imp.getByRole('button',{name:'Confirmar importación'}).waitFor();
      const finished=director.waitForResponse(r=>new URL(r.url()).pathname.endsWith('/studio-import'),{timeout:120000});
      await imp.getByRole('button',{name:'Confirmar importación'}).click();const resp=await finished;
      assert.equal(resp.status(),200,(await resp.text()).slice(0,240));const body=await resp.json();
      assert(body.rows>20);checks.push('Previewed and imported '+body.rows+' private records from an owned kit');
    }
    const tpl=await pane(director,'Nueva edición desde plantilla');
    await tpl.getByLabel('Identificador de nueva edición').fill('ensayo-concierto');await tpl.getByLabel('Nombre del evento').fill('Concierto de ensayo');
    await tpl.getByLabel('Fecha',{exact:true}).fill('2027-09-01');await tpl.getByLabel('Sede',{exact:true}).fill('Sede sintética');
    await tpl.getByLabel('Copiar presupuesto previsto').check();await tpl.getByLabel('Copiar tareas y calendario relativo').check();
    await submit(director,tpl,'Crear edición','studio-create');await director.getByRole('link',{name:'Abrir la nueva edición'}).click();
    await director.getByRole('heading',{name:'Producción de Concierto de ensayo'}).waitFor();
    const cloneBudget=await pane(director,'Presupuesto y simulación');await cloneBudget.getByText(/Sonido sintético/).waitFor();
    const cloneFund=await pane(director,'Auspicios y conciliación');assert.equal(await cloneFund.locator('li').count(),0);
    checks.push('Cloned a concert without contest, preserving budget and omitting signed sponsorship');
  } finally {
    fs.writeFileSync(path.join(cfg.out,'browser.json'),JSON.stringify({checks},null,2));
    console.log(checks.join('\n'));for(const ctx of contexts)await ctx.close();if(browser)await browser.close();server.close();
  }
})().catch(e=>{console.error(e);process.exitCode=1;});
