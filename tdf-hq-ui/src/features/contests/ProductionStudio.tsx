import { useState, type FormEvent, type ReactNode } from 'react';
import { ProductionScenarios } from './ProductionScenarios';
import type { Scenario } from './scenarios';
import KitImportForm from './KitImportForm';
import { Link } from 'react-router-dom';
import { downloadStorageUrl } from '../../api/contentStorage';
import { resolveApiBase } from '../../config/apiBase';
import { uploadToDrive } from '../../api/drive';
import { contests, textField, contestUploadKey } from './contest';

interface Budget { code:string; name:string; line_type:string; planned_cents:number; qty:number|null; unit_minor:number|null };
interface Sponsor { id:number; name:string; signed:boolean; agreement:string|null; cash_minor:number; kind_minor:number; received:number };
export interface ProductionItem { code:string; kind:string; title:string; detail:string; responsible:string; day_offset:number; due:string;
  done:boolean; version:number; asset:string|null; candidate:number|null; source:string|null };
export interface ProductionDesk {
  edition:{ contest:boolean; title:string; slug:string; venue:string; festival_day:string; capacity:number; crew:number; invitations:number; sellable:number; ticket_minor:number };
  production:boolean; finance:boolean; direction:boolean; jury:boolean; budget:Budget[]; cashMinor:number|null; scenarios:Scenario[]; sponsors:Sponsor[]; items:ProductionItem[];
  audit:{id:number; actor:number; action:string; at:string}[];
}
const money=(cents:number)=>new Intl.NumberFormat('es-EC',{style:'currency',currency:'USD'}).format(cents/100);
const kinds:Record<string,string>={task:'Tarea',stage:'Parrilla',risk:'Contingencia',campaign:'Campaña',history:'Archivo histórico',
  deliverable:'Prestación comercial',rights:'Autorización',terms:'Bases',jury:'Evaluación del jurado'};
function Field({name,label,type='text',value,required=true}:{name:string;label:string;type?:string;value?:string|number;required?:boolean}){
  return <label>{label}<input name={name} type={type} defaultValue={value} required={required}
    step={type==='number'?'1':undefined}/></label>;
}
function Section({title,children}:{title:string;children:ReactNode}){
  return <details><summary>{title}</summary>{children}</details>;
}
async function asset(form:FormData, previous?:string|null){
  const file=form.get('file');
  if (!(file instanceof File) || !file.size) return previous ?? null;
  const result=await uploadToDrive(file,{destination:'tdf',visibility:'private',idempotencyKey:contestUploadKey(file)});return result.id;
}
export default function ProductionStudio({edition,studio,refresh}:{edition:string;studio:ProductionDesk;refresh:()=>Promise<unknown>}) {
  const [busy,setBusy]=useState(false),[error,setError]=useState(''),[ok,setOk]=useState('');
  const [edit,setEdit]=useState<string>(''),[created,setCreated]=useState(''),[kind,setKind]=useState('task');
  const selected=studio.items.find(i=>i.code===edit), e=studio.edition;
  const act=(op:string,body:Record<string,unknown>)=>contests.act(edition,'studio-'+op,body);
  const handle=(work:(f:FormData)=>Promise<unknown>)=>(event:FormEvent<HTMLFormElement>)=>{
    event.preventDefault(); if(busy)return;
    const f=new FormData(event.currentTarget);setBusy(true);setOk('');setError('');
    void work(f).then(()=>refresh()).then(()=>setOk('Cambios guardados.')).catch((err:unknown)=>setError(err instanceof Error?err.message:'Error al guardar.')).finally(()=>setBusy(false));
  };
  const download=(id:string,name:string)=>{void downloadStorageUrl(resolveApiBase()+'/storage/files/'+encodeURIComponent(id),name)
    .catch((err:unknown)=>setError(err instanceof Error?err.message:'No se pudo descargar.'));};
  const model=(f:FormData,fields:string[])=>Object.fromEntries(fields.map(key=>[key,textField(f,key)]));
  const total=(type:string)=>studio.budget.filter(b=>b.line_type===type).reduce((v,b)=>v+b.planned_cents,0);
  const signed=studio.sponsors.reduce((v,s)=>v+(s.signed?s.cash_minor:0),0);
  const cash=studio.sponsors.reduce((v,s)=>v+s.received,0);
  const [sales,setSales]=useState(0);
  const units=Math.min(Math.max(0,sales),e.sellable);
  const net=total('income')-total('expense');
  return <section className="contest-panel"><h2>Producción de {e.title}</h2>
    <p>{e.venue} · {e.festival_day} · {e.sellable} cupos vendibles</p>
    {error&&<p role="alert">{error}</p>}{ok&&<p role="status">{ok}</p>}
    {created&&<Link to={'/concursos/'+created+'?produccion=1'}>Abrir la nueva edición</Link>}
    {studio.direction && <KitImportForm festivalDay={e.festival_day} edition={edition} refresh={refresh}/>}
    <fieldset disabled={busy} style={{border:0,padding:0}}>
    {studio.production&&<Section title="Aforo y personal"><form onSubmit={handle(f=>act('capacity',model(f,['capacity','crew','invitations','ticketMinor'])))}>
      <Field name="capacity" label="Aforo total" type="number" value={e.capacity}/><Field name="crew" label="Personal y artistas" type="number" value={e.crew}/>
      <Field name="invitations" label="Cortesías" type="number" value={e.invitations}/><Field name="ticketMinor" label="Precio de escenario por entrada (centavos USD)" value={e.ticket_minor} type="number"/>
      <button>Actualizar aforo</button></form></Section>}
    {(studio.production||studio.finance)&&<Section title="Presupuesto y simulación">
      <ul>{studio.budget.map(b=><li key={b.code}>{b.name} ({b.code}) · {money(b.planned_cents)} · {b.line_type==='expense'?'costo':'ingreso'}</li>)}</ul>
      <form onSubmit={handle(f=>act('budget',model(f,['code','name','type','qty','unitMinor'])))}>
        <Field name="code" label="Código del rubro"/><Field name="name" label="Nombre del rubro"/>
        <label>Tipo<select name="type"><option value="expense">Costo</option><option value="income">Ingreso adicional</option></select></label>
        <Field name="qty" label="Cantidad" type="number"/><Field name="unitMinor" label="Precio unitario (centavos USD)" type="number"/>
        <button>Guardar rubro</button></form>
      {studio.finance&&<><label>Entradas previstas<input type="number" min={0} max={e.sellable} value={units} onChange={ev=>setSales(Number(ev.target.value))}/></label>
      <p>Margen proyectado con auspicio firmado y precio uniforme: {money(net+signed+units*e.ticket_minor)}.</p>
      <p>Entradas para cubrir costos: {e.ticket_minor>0?Math.max(0,Math.ceil((-net-signed)/e.ticket_minor)):'Define el precio de escenario'}.
        Auspicio acreditado: {money(cash)}.</p></>}</Section>}
    {studio.finance&&<><p>Caja contabilizada en USD: {money(studio.cashMinor??0)}</p><ProductionScenarios scenarios={studio.scenarios} capacity={e.capacity} reserved={e.crew+e.invitations} fixed={total('expense')} income={total('income')} money={money} save={async values=>{await act('scenario',values);await refresh();}}/></>}
    {studio.finance&&<Section title="Auspicios y conciliación">
      <ul>{studio.sponsors.map(s=><li key={s.id}>{s.name} · #{s.id} · {s.signed?'Firmado':'Propuesta'} · {money(s.cash_minor)} en efectivo · {money(s.kind_minor)} en especie · {money(s.received)} acreditados {s.agreement&&<button type="button" onClick={()=>download(s.agreement!,s.name)}>Descargar contrato</button>}</li>)}</ul>
      <form onSubmit={handle(f=>act('sponsor',model(f,['name','cashMinor','kindMinor'])))}>
       <Field name="name" label="Nombre de la marca"/><Field name="cashMinor" label="Efectivo propuesto (centavos USD)" type="number"/><Field name="kindMinor" label="Especie propuesta (centavos USD)" type="number" value={0}/>
       <button>Guardar propuesta</button></form>
      <form onSubmit={handle(async f=>act('sign',{sponsor:textField(f,'sponsor'),asset:await asset(f)}))}>
        <Field name="sponsor" label="Número de auspicio" type="number"/><label>Contrato firmado<input type="file" name="file" required/></label><button>Registrar contrato</button></form>
      <form onSubmit={handle(f=>act('credit',model(f,['sponsor','minor','ref'])))}>
        <Field name="sponsor" label="Auspicio que recibe el abono" type="number"/><Field name="ref" label="Referencia única del abono"/>
        <Field name="minor" label="Importe acreditado (centavos USD)" type="number"/><button>Conciliar abono</button></form></Section>}
    <Section title="Tareas, programa, archivo y autorizaciones">
      <ul>{studio.items.map(i=><li key={i.code}><button type="button" onClick={()=>{setEdit(i.code);setKind(i.kind);}}>{i.title}</button> · {kinds[i.kind]} · {i.due} · {i.done?'Completado':'Pendiente'} {i.asset&&<button type="button" onClick={()=>download(i.asset!,i.title)}>Descargar adjunto</button>}</li>)}</ul>
      <button type="button" onClick={()=>{setEdit('');setKind('task');}}>Nuevo registro</button>
      <form key={edit+'-'+(selected?.version??0)} onSubmit={handle(async f=>act('item',{...model(f,['code','title','detail','responsible','offset','source','candidate']),
        kind,done:f.has('done'),asset:await asset(f,selected?.asset),version:selected?.version??0}))}>
        <Field name="code" label="Código estable" value={selected?.code}/><label>Clase de registro<select value={kind} onChange={ev=>setKind(ev.target.value)}>{Object.entries(kinds).filter(([k])=>studio.direction||(!['rights','terms'].includes(k)&&(k!=='jury'||studio.jury))).map(([k,v])=><option key={k} value={k}>{v}</option>)}</select></label>
        <Field name="title" label="Título" value={selected?.title}/><label>Detalle o texto íntegro<textarea name="detail" defaultValue={selected?.detail} rows={5}/></label>
        <Field name="responsible" label="Responsable (ID de cuenta para jurado)" value={selected?.responsible} required={false}/>
        <Field name="offset" label="Días respecto al evento" type="number" value={selected?.day_offset??0}/>
        <Field name="candidate" label="Folio de candidatura (jurado o derechos)" type="number" value={selected?.candidate??''} required={false}/>
        <Field name="source" label="Procedencia y créditos" value={selected?.source??''} required={false}/>
        <label>Adjunto privado<input type="file" name="file"/></label>
        <label><input type="checkbox" name="done" defaultChecked={selected?.done}/> Completado o aprobado</label><button>Guardar versión</button></form></Section>
    {studio.direction&&<Section title="Acceso del equipo"><form onSubmit={handle(f=>act('grant',{...model(f,['party','role']),active:f.has('active')}))}>
      <Field name="party" label="ID de cuenta TDF" type="number"/><label>Función<select name="role"><option value="production">Producción</option><option value="finance">Finanzas</option><option value="jury">Jurado</option></select></label>
      <label><input type="checkbox" name="active" defaultChecked/> Acceso activo</label><button>Guardar acceso</button></form></Section>}
    {studio.production&&<Section title="Nueva edición desde plantilla"><form onSubmit={handle(async f=>{
      const slug=textField(f,'slug');await act('create',{...model(f,['slug','title','date','venue']),contest:f.has('contest'),copyTasks:f.has('copyTasks'),copyBudget:f.has('copyBudget')});setCreated(slug);
    })}><Field name="slug" label="Identificador de nueva edición"/><Field name="title" label="Nombre del evento"/><Field name="date" label="Fecha" type="date"/><Field name="venue" label="Sede"/>
      <label><input type="checkbox" name="contest"/> Incluye concurso</label><label><input type="checkbox" name="copyTasks"/> Copiar tareas y calendario relativo</label>
      <label><input type="checkbox" name="copyBudget"/> Copiar presupuesto previsto</label><button>Crear edición</button></form></Section>}
    </fieldset></section>;
}
