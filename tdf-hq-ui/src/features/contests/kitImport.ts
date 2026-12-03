import { unzipSync, strFromU8 } from 'fflate';

export interface KitRow { [key:string]:string|number|undefined; op:string; code:string; kind?:string; title?:string; name?:string; detail?:string; source?:string; type?:string; qty?:number; unitMinor?:number; responsible?:string; asset?:string; offset?:number }
export interface Kit {digest:string; rows:KitRow[]; files:{file:File;row:KitRow}[]}
const maxBytes=24*1024*1024;
function extract(bytes:Uint8Array) {
  let total=0;
  return unzipSync(bytes,{filter:file=>{
    if(file.name.startsWith('/')||file.name.split('/').some(p=>p==='..')||file.name.includes('\\')) throw new Error('Ruta de archivo inválida.');
    if(file.name.endsWith('/')||file.name.split('/').some(p=>p.startsWith('.')))return false;
    total+=file.originalSize;
    if(total>maxBytes||file.originalSize>maxBytes)throw new Error('El contenido descomprimido supera el límite de 24 MB.');
    return true;
  }});
}
function xml(bytes:Uint8Array|undefined) {
  if(!bytes)throw new Error('Falta una estructura obligatoria del libro.');
  const doc=new DOMParser().parseFromString(strFromU8(bytes),'application/xml');
  if(doc.getElementsByTagName('parsererror').length)throw new Error('Hoja electrónica dañada.');
  return doc;
}
function book(bytes:Uint8Array) {
  const files=extract(bytes);
  const strings=files['xl/sharedStrings.xml'] ? [...xml(files['xl/sharedStrings.xml']).getElementsByTagName('si')].map(s=>s.textContent??'') : [];
  const rels=new Map([...xml(files['xl/_rels/workbook.xml.rels']).getElementsByTagName('Relationship')].map(r=>[r.getAttribute('Id'),r.getAttribute('Target')??'']));
  return [...xml(files['xl/workbook.xml']).getElementsByTagName('sheet')].map(sheet=>{
    const target=rels.get(sheet.getAttribute('r:id'));if(!target)throw new Error('Pestaña sin contenido.');
    const source=files[target.startsWith('/')?target.slice(1):'xl/'+target];
    const rows=[...xml(source).getElementsByTagName('row')].map(row=>{
      const cols:Record<string,string>={};
      for(const c of row.getElementsByTagName('c')) {
        const val=c.getElementsByTagName('v')[0]?.textContent??'';
        const col=(c.getAttribute('r')??'').replace(/[0-9]+$/,'');
        cols[col]=c.getAttribute('t')==='s'?(strings[Number(val)]??''):c.getAttribute('t')==='inlineStr'?(c.textContent??''):val;
      }
      return {index:Number(row.getAttribute('r')),cols};
    });
    return {name:sheet.getAttribute('name')??'',rows};
  });
}
const kinds:Record<string,string>={Hitos:'task',Parrilla:'stage',Campaña:'campaign',Auspicios:'deliverable',Validaciones:'risk',Sesiones:'stage',Cierre:'task'};
const mime:Record<string,string>={md:'text/markdown',png:'image/png',docx:'application/vnd.openxmlformats-officedocument.wordprocessingml.document',xlsx:'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet'};
// The original window remains in detail. Its first proposed day becomes the
// relative milestone that shifts when production clones a new edition.
function relativeStart(label:string,festivalDay:string):number|undefined {
  const months=['ene','feb','mar','abr','may','jun','jul','ago','sep','oct','nov','dic'];
  const match=/^(?:(\d{1,2})(?:\s*[-–y]\s*\d{1,2})?\s+)?([a-záéíóú]{3,})/i.exec(label.trim());
  if(!match?.[2])return undefined;
  const month=months.indexOf(match[2].slice(0,3).toLowerCase());
  if(month<0)return undefined;
  const festival=Date.parse(festivalDay+'T00:00:00Z');
  const due=Date.UTC(new Date(festival).getUTCFullYear(),month,Number(match[1]??1));
  return Math.round((due-festival)/86400000);
}
export async function readKit(zip:File,festivalDay:string):Promise<Kit> {
  if(zip.size>maxBytes)throw new Error('El ZIP supera 24 MB.');
  const bytes=await zip.arrayBuffer();
  const digest=Array.from(new Uint8Array(await crypto.subtle.digest('SHA-256',bytes)),n=>n.toString(16).padStart(2,'0')).join('');
  const rows:KitRow[]=[];const files:Kit['files']=[];
  for(const [path,data] of Object.entries(extract(new Uint8Array(bytes))).sort(([a],[b])=>a.localeCompare(b))) {
    const parts=path.split('/'),name=parts.at(-1)??'',ext=name.split('.').at(-1)??'';
    if(!mime[ext])continue;
    const slug=parts.slice(parts.length>1?1:0).join('/').replace(/[^\p{L}\d.-]/gu,'-');
    const source='Kit / '+parts.join('/');
    const doc:KitRow={op:'studio-item',code:'kit-archivo-'+slug,kind:name==='bases.md'?'terms':'history',title:name,detail:ext==='md'?strFromU8(data):name,source};
    rows.push(doc);
    files.push({row:doc,file:new File([Uint8Array.from(data).buffer],name,{type:mime[ext]})});
    if(parts.includes('plantillas') || !['presupuesto.xlsx','control-operativo.xlsx'].includes(name))continue;
    const sheets=book(data);
    if(name==='presupuesto.xlsx'){
      const settings=sheets.find(s=>s.name==='Decisión'),scenarios=sheets.find(s=>s.name==='Escenarios');
      if(!settings||!scenarios)throw new Error('Faltan Decisión o Escenarios en el presupuesto.');
      const setting=(index:number)=>Number(settings.rows.find(r=>r.index===index)?.cols['B']);
      for(const column of ['B','C','D']){
        const cell=(index:number)=>scenarios.rows.find(r=>r.index===index)?.cols[column]??'';
        const title=cell(2);
        rows.push({op:'studio-scenario',code:'kit-escenario-'+column,name:title,tickets:Number(cell(3)),applications:Number(cell(4)),sponsor_minor:Math.round(Number(cell(5))*100),barter_minor:Math.round(Number(cell(6))*100),
          early_qty:setting(6),general_qty:setting(8),early_minor:Math.round(setting(7)*100),general_minor:Math.round(setting(9)*100),last_minor:Math.round(setting(10)*100),registration_minor:Math.round(setting(11)*100),
          fee_bps:Math.round((setting(12)+setting(13))*10000),cost_per_head:Math.round(setting(14)*100),contingency_bps:Math.round(setting(15)*10000)});
      }
    }
    for(const sh of sheets){
      const ops=name==='control-operativo.xlsx';
      const header=sh.rows.find(r=>r.index===(ops?3:2))?.cols??{};
      const ownerColumn=Object.keys(header).find(c=>header[c]==='Responsable');
      for(const {index,cols} of sh.rows){
        if(index<=(ops?3:2)||!cols['A'])continue;
        const code='kit-'+sh.name+'-'+index,title=cols['A'], detail=Object.entries(cols).filter(([,v])=>v).map(([c,v])=>(header[c]??c)+': '+v).join('\n');
        if(sh.name==='Costos'&&cols['C']&&Number.isFinite(Number(cols['B']))&&!/total/i.test(title)) {
          rows.push({op:'studio-budget',code,name:title,type:'expense',qty:1,unitMinor:Math.round(Number(cols['B'])*100)});
        } else if(sh.name!=='Costos'){
          rows.push({op:'studio-item',kind:kinds[sh.name]??'history',code,title:sh.name+' · '+title.slice(0,160),detail,source:source+' / '+sh.name+' / '+index,
            offset:['Hitos','Campaña'].includes(sh.name)?relativeStart(title,festivalDay):undefined,
            responsible:ownerColumn?cols[ownerColumn]:undefined});
        }
      }
    }
  }
  if(!rows.some(row=>row.op==='studio-budget')||!rows.some(row=>row.kind==='task'))throw new Error('Selecciona el kit con presupuesto y control operativo.');
  return {digest,rows,files};
}
