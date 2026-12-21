import { useState, type FormEvent } from 'react';
import { evaluate, scenarioFields, type Scenario } from './scenarios';
import { textField } from './contest';

export function ProductionScenarios({scenarios,capacity,reserved,fixed,income,save,money}:{scenarios:Scenario[];capacity:number;reserved:number;
  fixed:number;income:number;save:(values:Record<string,string>)=>Promise<unknown>;money:(n:number)=>string}){
  const [selected,setSelected]=useState(''),[status,setStatus]=useState(''),[busy,setBusy]=useState(false);
  const current=scenarios.find(s=>s.name===selected);
  async function submit(ev:FormEvent<HTMLFormElement>){
    ev.preventDefault();if(busy)return;const f=new FormData(ev.currentTarget);setBusy(true);
    try{await save(Object.fromEntries(['name',...Object.keys(scenarioFields)].map(key=>[key,textField(f,key)])));setStatus('Escenario guardado.');}
    catch(e){setStatus(e instanceof Error?e.message:'Error al guardar.');}finally{setBusy(false);}
  }
  return <details><summary>Escenarios financieros</summary><ul>{scenarios.map(s=>{
    const out=evaluate(s,capacity,reserved,fixed,income);
    return <li key={s.name}><button type="button" onClick={()=>setSelected(s.name)}>{s.name}</button> · {out.tickets} entradas · Margen {money(out.margin)} · Equilibrio {out.breakEven??'fuera del aforo'}</li>;
  })}</ul><button type="button" onClick={()=>setSelected('')}>Nuevo escenario</button>
  <form key={selected} onSubmit={ev=>void submit(ev)}><label>Nombre del escenario<input name="name" defaultValue={current?.name} required/></label>
    {Object.entries(scenarioFields).map(([key,label])=><label key={key}>{label}<input name={key} type="number" min={0} step={1} required defaultValue={current?.[key as keyof typeof scenarioFields]??0}/></label>)}
    <button disabled={busy}>Guardar escenario</button></form>{status&&<p role="status">{status}</p>}</details>;
}
