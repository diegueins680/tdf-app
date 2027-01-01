/* Browser entry point for the owned test-event-production-browser.py fixture. */
const assert=require('node:assert/strict'),fs=require('node:fs'),path=require('node:path'),http=require('node:http');
const {chromium}=require('playwright');
const cfg=JSON.parse(fs.readFileSync(0,'utf8')),api=new URL(cfg.origin);
assert.equal(api.hostname,'127.0.0.1');assert.equal(api.protocol,'http:');
const checks=[];
let passed=false;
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
  const authHeaders=new WeakMap();
  try{
    browser=await chromium.launch({channel:process.env.TDF_BROWSER_CHANNEL||undefined,headless:true});
    async function persona(role,width=1200,edition='spacetrip-2027'){
      const ctx=await browser.newContext({viewport:{width,height:840},locale:'es-EC',serviceWorkers:'block'});contexts.push(ctx);
      await ctx.route('**/*',async route=>{
        const req=route.request(),url=new URL(req.url());
        if(url.origin==='https://api.tdfrecords.net' && /^\/assets\/serve\/content\/[a-f0-9-]+\.(wav|webm)$/.test(url.pathname))
          return route.fulfill({response:await route.fetch({url:cfg.origin+url.pathname,maxRedirects:0})});
        if(url.origin!==origin)return route.abort();
        if(!['xhr','fetch'].includes(req.resourceType()))return route.continue();
        const res=await route.fetch({url:cfg.origin+url.pathname+url.search,maxRedirects:0});
        return route.fulfill({response:res});
      });
      const page=await ctx.newPage();page.setDefaultTimeout(10000);
      page.on('response',async r=>{if(r.status()>=400 && ['xhr','fetch'].includes(r.request().resourceType()))console.log(role,r.status(),new URL(r.url()).pathname,(await r.text().catch(()=>'' )).slice(0,120));});
      await page.goto(origin+'/login?redirect='+encodeURIComponent('/concursos/'+edition));
      const user=page.locator('input[autocomplete=username]').first();
      await user.fill(role+'@studio.example.test');await page.locator('input[autocomplete=current-password]').first().fill('Rehearsal-studio-34217');
      const auth=page.waitForResponse(r=>r.request().method()==='POST' && new URL(r.url()).pathname==='/login');
      await user.locator('xpath=ancestor::form').locator('button[type=submit]').click();
      const response=await auth;assert.equal(response.status(),200,'login status '+response.status()+': '+(response.status()!==200?(await response.text()).slice(0,160):''));
      authHeaders.set(page,{Authorization:'Bearer '+(await response.json()).token});
      await page.waitForURL('**/concursos/'+edition+'*',{timeout:25000,waitUntil:'domcontentloaded'}).catch(async err=>{console.error('login landed on',new URL(page.url()).pathname,await page.locator('[role=alert]').allTextContents());throw err;});return page;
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
    const fileRequest=finance.waitForResponse(r=>new URL(r.url()).pathname.startsWith('/storage/files/'));
    const download=finance.waitForEvent('download');await fund.getByRole('button',{name:'Descargar contrato'}).click();
    const artifact=await download;assert.equal(fs.readFileSync(await artifact.path(),'utf8'),'Synthetic agreement, no commercial effects.');
    checks.push('Finance proposed, signed, downloaded and credited a contract; retried the same bank reference');
    const contractPath=new URL((await fileRequest).url()).pathname;
    const admin=await persona('admin'),adminFund=await pane(admin,'Auspicios y conciliación');
    const adminDownload=admin.waitForEvent('download');
    await adminFund.getByRole('button',{name:'Descargar contrato'}).click();
    assert.equal(fs.readFileSync(await (await adminDownload).path(),'utf8'),'Synthetic agreement, no commercial effects.');
    assert.equal((await prod.request.get(cfg.origin+contractPath,{headers:authHeaders.get(prod)})).status(),404);
    checks.push('Strict administrator downloaded the signed contract and production-only access was denied');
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
      assert(body.rows>=6);checks.push('Previewed and imported '+body.rows+' private records from an owned kit');
    }
    const tpl=await pane(prod,'Nueva edición desde plantilla');
    await tpl.getByLabel('Identificador de nueva edición').fill('ensayo-concierto');await tpl.getByLabel('Nombre del evento').fill('Concierto de ensayo');
    await tpl.getByLabel('Fecha',{exact:true}).fill('2027-09-01');await tpl.getByLabel('Sede',{exact:true}).fill('Sede sintética');
    await tpl.getByLabel('Copiar presupuesto previsto').check();await tpl.getByLabel('Copiar tareas y calendario relativo').check();
    await submit(prod,tpl,'Crear edición','studio-create');
    const cloned=prod.waitForResponse(r=>new URL(r.url()).pathname==='/contests/ensayo-concierto/desk');
    await prod.getByRole('link',{name:'Abrir la nueva edición'}).click();
    const event=(await (await cloned).json()).studio.edition.event_id;
    const tier=await prod.request.post(cfg.origin+'/social-events/events/'+event+'/ticket-tiers',{
      headers:authHeaders.get(prod),data:{ticketTierCode:'rehearsal',ticketTierName:'Ensayo',ticketTierPriceCents:100,
        ticketTierCurrency:'USD',ticketTierQuantityTotal:1,ticketTierQuantitySold:0,ticketTierActive:false}
    });
    assert(tier.ok(),'Cloning producer could not create an inactive ticket tier: '+tier.status()+' '+await tier.text());
    checks.push('Producer created a private concert and managed its inactive ticket tier under their own account');
    await director.goto(origin+'/concursos/ensayo-concierto');
    await director.getByRole('heading',{name:'Producción de Concierto de ensayo'}).waitFor();
    const cloneBudget=await pane(director,'Presupuesto y simulación');await cloneBudget.getByText(/Sonido sintético/).waitFor();
    const cloneFund=await pane(director,'Auspicios y conciliación');assert.equal(await cloneFund.locator('li').count(),0);
    checks.push('Cloned a concert without contest, preserving budget and omitting signed sponsorship');
    assert.equal(await director.getByText('Producción del concurso',{exact:true}).count(),0);
    const work='ensayo-festival', fixtureDay=d=>new Date(Date.now()+d*86400000).toISOString().slice(0,10);
    const setup=await pane(director,'Nueva edición desde plantilla');
    await setup.getByLabel('Identificador de nueva edición').fill(work);
    await setup.getByLabel('Nombre del evento').fill('Festival de ensayo');
    await setup.getByLabel('Fecha',{exact:true}).fill(fixtureDay(15));
    await setup.getByLabel('Sede',{exact:true}).fill('Domo de ensayo');
    await setup.getByLabel('Incluye concurso').check();
    await submit(director,setup,'Crear edición','studio-create');
    await director.getByRole('link',{name:'Abrir la nueva edición'}).click();
    const terms='Bases sintéticas del ensayo de música original, grabación y devoluciones, sin efectos comerciales.';
    const items=await pane(director,'Tareas, programa, archivo y autorizaciones');
    async function item(scope,page,code,kind,title,detail,done,candidate='',assigned='',file=false){
      await scope.getByRole('button',{name:'Nuevo registro'}).click();
      await scope.getByLabel('Código estable').fill(code);await scope.getByLabel('Clase de registro').selectOption(kind);
      await scope.getByLabel('Título',{exact:true}).fill(title);await scope.getByLabel('Detalle o texto íntegro').fill(detail);
      if(candidate)await scope.getByLabel('Folio de candidatura',{exact:false}).fill(candidate);
      if(assigned)await scope.getByLabel('Responsable (ID de cuenta para jurado)').fill(assigned);
      if(file)await scope.getByLabel('Adjunto privado').setInputFiles({name:'derechos.txt',mimeType:'text/plain',buffer:Buffer.from(detail)});
      if(done)await scope.getByLabel('Completado o aprobado').check();
      await submit(page,scope,'Guardar versión','studio-item');
    }
    await item(items,director,'bases-v1','terms','Bases aprobadas de ensayo',terms,true);
    const grants=await pane(director,'Acceso del equipo');
    await grants.getByLabel('ID de cuenta TDF').fill(String(cfg.users.jury));await grants.locator('select').selectOption('jury');
    await submit(director,grants,'Guardar acceso','studio-grant');
    const mgmt=await pane(director,'Producción del concurso');
    for(const [key,value] of Object.entries({title:'Festival de ensayo',venue:'Domo de ensayo',showDate:fixtureDay(15),genres:cfg.genre,registrationStarts:fixtureDay(-1)+'T10:00',registrationEnds:fixtureDay(2)+'T10:00',opens:fixtureDay(3)+'T10:00',closes:fixtureDay(5)+'T10:00',eventId:'7001',tierId:'7001',terms})){
      await mgmt.locator('[name='+key+']').fill(value);
    }
    async function action(page,scope,label,op,status=200){
      const result=page.waitForResponse(r=>r.request().method()==='POST'&&new URL(r.url()).pathname.endsWith('/'+op));
      await scope.getByRole('button',{name:label,exact:true}).click();const r=await result.catch(async e=>{console.error(op,await page.locator('[role=alert]').allTextContents());throw e;});
      assert.equal(r.status(),status,op+' '+(await r.text()).slice(0,300));
    }
    await action(director,mgmt,'Guardar y programar','configure');
    await director.getByRole('heading',{name:'Convocatoria abierta'}).waitFor();
    checks.push('Director approved versioned terms and opened only the synthetic edition with a dedicated sandbox tier');
    const entries=[];
    for(const role of ['artist1','artist2']){
      const artist=await persona(role,role==='artist1'?390:1200,work);
      await artist.getByLabel('Canción original').fill('Canción '+role);
      await artist.getByLabel('Grabación pública',{exact:false}).setInputFiles({name:'cancion.wav',mimeType:'audio/wav',buffer:fs.readFileSync(path.join(cfg.out,'cancion.wav'))});
      await artist.getByLabel('Créditos de composición e interpretación').fill('Composición e interpretación de '+role);
      await artist.getByLabel('Declaro mi representación',{exact:false}).check();
      await action(artist,artist,'Guardar candidatura','apply');
      const folio=await artist.getByText(/^Folio #/).innerText();entries.push(folio.match(/#(\d+)/)[1]);
      checks.push(role+' submitted an original audio file, accepted terms and received a folio');
      await artist.getByRole('link',{name:/Pagar inscripción/}).click();
      await artist.getByLabel('Nombre completo').fill('Ensayo '+role);
      await artist.getByLabel(/^Correo/).fill(role+'@studio.example.test');
      await artist.getByRole('checkbox',{name:/Acepto los términos/}).check();
      await artist.getByRole('button',{name:'Continuar al pago'}).click();
      await artist.getByRole('button',{name:/Transferencia bancaria/i}).first().click().catch(async e=>{
        console.error('Sandbox checkout',await artist.locator('[role=alert]').allTextContents(),await artist.getByRole('button').allTextContents());throw e;
      });
      await artist.getByLabel('Número de comprobante de la transferencia').fill('ensayo-'+role);
      await artist.getByRole('button',{name:'Ya transferí'}).click();
      await artist.getByText('Recibimos tu referencia',{exact:false}).waitFor();
      await director.reload();const review=await pane(director,'Producción del concurso');
      const bank=await pane(director,'Revisar transferencias de inscripción');
      await bank.getByLabel('Nota de revisión (obligatoria)').fill('Conciliación de prueba en el banco simulado.');
      await action(director,bank,'Aprobar y emitir','review');checks.push(role+' transfer evidence verified and tickets issued through the native organizer panel');
      await review.getByRole('combobox',{name:/^Acción/}).selectOption('approve');await review.getByLabel('Número de candidatura').fill(entries.at(-1));
      await action(director,review,'Registrar decisión','approve');
      checks.push(role+' created a ticket order, reported a simulated transfer, and was admitted after independent settlement');
    }
    function advance(phase){
      assert.match(process.env.PGDATABASE,/^tdf_production_rehearsal_[a-f0-9]{12}$/);
      const times={voting:"registration_starts=now()-interval '7 days',registration_ends=now()-interval '6 days',opens_at=now()-interval '5 days'",closed:"closes_at=now()-interval '2 minutes'",decision:"closes_at=now()-interval '3 days'",retention:"show_date=(now() AT TIME ZONE 'America/Guayaquil')::date-31"};
      assert(Object.hasOwn(times,phase));require('node:child_process').execFileSync('psql',['-Xq','-v','ON_ERROR_STOP=1','-c',"UPDATE music_contest SET "+times[phase]+" WHERE slug='ensayo-festival' AND enabled"]);
    }
    advance('voting');const voter=await persona('fan',390,work);
    for(const role of ['artist1','artist2']){
      const card=voter.locator('article').filter({has:voter.getByRole('heading',{name:'Canción '+role})});
      await card.getByRole('button',{name:'Seguir al artista'}).click();await card.getByRole('button',{name:'Dejar de seguir'}).waitFor();
      await action(voter,card,'Reaccionar','react');await card.getByText('4 puntos').waitFor();
    }
    assert.equal(await voter.getByText(/Puesto 1/).count(),2);advance('closed');await voter.reload();
    const obs=await pane(voter,'Observaciones y reclamos');
    await obs.getByLabel('Hecho, candidatura y evidencia').fill('Solicito revisión documentada del empate de ensayo.');
    await action(voter,obs,'Registrar observación','observe');
    const claim=(await obs.getByText(/^Folio #/).innerText()).match(/#(\d+)/)[1];
    advance('decision');await director.reload();const decisions=await pane(director,'Producción del concurso');
    async function decide(op,reason,status=200){
      await decisions.getByRole('combobox',{name:/^Acción/}).selectOption(op);
      if(op==='resolve')await decisions.getByLabel('Folio del reclamo').fill(claim);
      else await decisions.getByLabel('Número de candidatura').fill(entries[1]);
      if(op==='publish'){assert(await decisions.getByRole('button',{name:'Registrar decisión'}).isDisabled());return;}
      else await decisions.getByLabel('Fundamento de la decisión').fill(reason);
      await action(director,decisions,'Registrar decisión',op,status);
    }
    await decide('winner','Acta preliminar del jurado',409);
    await decide('resolve','Revisado el empate de ambas candidaturas.');
    await decide('winner','Sin acta del jurado asignado',409);
    const directorItems=await pane(director,'Tareas, programa, archivo y autorizaciones');
    await item(directorItems,director,'jurado-final','jury','Evaluación de desempate','Evaluar interpretación del repertorio.',false,entries[1],String(cfg.users.jury));
    const judge=await persona('jury',390,work),scores=await pane(judge,'Tareas, programa, archivo y autorizaciones');
    await scores.getByRole('button',{name:'Evaluación de desempate'}).click();
    await scores.getByLabel('Detalle o texto íntegro').fill('Acta de ensayo: interpretación y originalidad, 9/10.');
    await scores.getByLabel('Completado o aprobado').check();await submit(judge,scores,'Guardar versión','studio-item');
    await decide('winner','Acta de jurado del ensayo: interpretación y originalidad, 9/10.');
    await decide('publish','',409);
    await item(directorItems,director,'licencia','rights','Permisos del repertorio','Licencia de ensayo de cuatro temas: Uno, Dos, Tres y Cuatro. Créditos de la segunda banda.',true,entries[1],'',true);
    checks.push('Tie at four points each, public observation, blocked award, documented resolution, scoped juror, one winner and blocked premiere without rights');
    await decisions.getByLabel('Repertorio, un tema por línea',{exact:false}).fill('Uno\nDos\nTres\nCuatro');
    await decisions.getByLabel('Créditos del estreno').fill('Composición e interpretación, artista de ensayo. Grabación, TDF.');
    await decisions.getByLabel('Máster de audio').setInputFiles({name:'master.wav',mimeType:'audio/wav',buffer:fs.readFileSync(path.join(cfg.out,'cancion.wav'))});
    await decisions.getByLabel('Máster de video').setInputFiles({name:'master.webm',mimeType:'video/webm',buffer:fs.readFileSync(path.join(cfg.out,'escena.webm'))});
    await action(director,decisions,'Registrar decisión','publish');
    await voter.reload();await voter.getByRole('link',{name:'Ver la sesión en TDF Records'}).click();
    const premiere=voter.locator('section').filter({has:voter.getByRole('heading',{name:/Sesión en vivo/})}).first();
    const audio=premiere.locator('audio'),video=premiere.locator('video');await video.waitFor();
    const listened=voter.waitForResponse(r=>r.request().method()==='POST'&&new URL(r.url()).pathname.endsWith('/listen'),{timeout:65000});
    await audio.evaluate(async el=>{el.muted=true;await el.play();});
    assert.equal((await listened).status(),200);assert(await video.evaluate(el=>el.readyState>=1));
    advance('retention');await director.reload();const report=await pane(director,'Producción del concurso');
    await report.getByText(/Canción artist2 · 1 fans adquiridos · 1 retenidos a 30 días · 1 regresos al estreno · 1 escuchas/).waitFor();
    checks.push('Four-song native Records session with rights, real audio/video, 30 seconds of playback, retained fan and deduplicated return on synthetic day 30');
    const expectedAudio=await audio.getAttribute('src'),expectedVideo=await video.getAttribute('src');
    const returned=voter.waitForResponse(r=>r.request().method()==='POST'&&new URL(r.url()).pathname.endsWith('/visit')
      &&r.request().postDataJSON()?.entry===Number(entries[1]),{timeout:20000});
    await premiere.getByRole('link',{name:'Abrir ficha en Records'}).click();
    await voter.waitForURL(/\/records\?session=[0-9a-f-]+$/);
    assert.equal((await returned).status(),200);
    const selected=voter.locator('.MuiCard-root[tabindex="-1"]').filter({has:voter.locator('video')});
    assert.equal(await selected.locator('video').getAttribute('src'),expectedVideo);
    assert.equal(await selected.locator('audio').getAttribute('src'),expectedAudio);
    await selected.locator('video').evaluate(async el=>{el.muted=true;await el.play();el.pause();});
    checks.push('Canonical Records URL selected the published session, counted the fan return for the winning entry and played the same native master');
    const buyers=[prod,fan];
    await Promise.all(buyers.map(async (page,index)=>{
      await page.goto(origin+'/eventos/7002/entradas');
      await page.getByLabel('Nombre completo').fill('Asistente '+index);
      await page.getByLabel(/^Correo/).fill('aforo'+index+'@studio.example.test');
      await page.getByRole('checkbox',{name:/Acepto los términos/}).check();
    }));
    const reservations=await Promise.all(buyers.map(async page=>{
      const result=page.waitForResponse(r=>r.request().method()==='POST' && new URL(r.url()).pathname==='/public/events/7002/ticket-orders');
      await page.getByRole('button',{name:'Continuar al pago'}).click();return (await result).status();
    }));
    assert.equal(reservations.filter(s=>s>=200&&s<300).length,1);
    assert.equal(reservations.filter(s=>s===409).length,1);
    checks.push('Two concurrent browser orders competed for one event seat across a tier with ten available; exactly one reservation succeeded');
    passed=true;
  } finally {
    fs.writeFileSync(path.join(cfg.out,'browser.json'),JSON.stringify({revision:cfg.revision,passed,scope:'isolated-postgres-and-browser',kit:cfg.kitSource,checks},null,2));
    console.log(checks.join('\n'));
    // A page may still be polling when its context closes. Its pending route.fetch then rejects
    // inside the route handler, where nothing catches it, and the run exits 1 after every check passed.
    for(const ctx of contexts){await ctx.unrouteAll({behavior:'ignoreErrors'});await ctx.close();}
    if(browser)await browser.close();server.close();
  }
})().catch(e=>{console.error(e);process.exitCode=1;});
