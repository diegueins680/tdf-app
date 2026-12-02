import { useState } from 'react';
import { uploadToDrive } from '../../api/drive';
import { contests } from './contest';
import { readKit, type Kit } from './kitImport';
export default function KitImportForm({edition,festivalDay,refresh}:{edition:string;festivalDay:string;refresh:()=>Promise<unknown>}) {
  const [kit,setKit]=useState<Kit>(),[notice,setNotice]=useState(''),[busy,setBusy]=useState(false);
  async function preview(file?:File) {
    setKit(undefined);setNotice('');if(!file)return;setBusy(true);
    try{setKit(await readKit(file,festivalDay));}catch(e){setNotice(e instanceof Error?e.message:'Error de lectura.');}finally{setBusy(false);}
  }
  async function save(){
    if(!kit||busy)return;setBusy(true);
    try{
      const rows=kit.rows.map(r=>({...r}));
      for(const [i,{file,row}] of kit.files.entries()){
        setNotice('Cargando archivo '+(i+1)+' de '+kit.files.length);
        const hash=await crypto.subtle.digest('SHA-256',new TextEncoder().encode(kit.digest+'-'+i));
        const key=Array.from(new Uint8Array(hash),v=>v.toString(16).padStart(2,'0')).join('');
        const result=await uploadToDrive(file,{visibility:'private',destination:'tdf',idempotencyKey:key});
        const copy=rows.find(r=>r.code===row.code);if(copy)copy.asset=result.id;
      }
      await contests.act(edition,'studio-import',{digest:kit.digest,rows});
      await refresh();setNotice('Kit importado. Repetir el mismo ZIP conserva los registros.');setKit(undefined);
    }catch(e){setNotice(e instanceof Error?e.message:'Importación interrumpida.');}finally{setBusy(false);}
  }
  return <details><summary>Importar kit de producción</summary>
    <label>Kit de producción ZIP<input type="file" accept=".zip" disabled={busy} onChange={e=>void preview(e.target.files?.[0])}/></label>
    {kit&&<><p>{kit.rows.length} registros y {kit.files.length} archivos privados para {edition}.</p><ul>{kit.rows.slice(0,5).map(row=><li key={row.code}>{row.title??row.name}</li>)}</ul>
      <button type="button" disabled={busy} onClick={()=>void save()}>Confirmar importación</button></>}
    {notice&&<p role="status">{notice}</p>}</details>;
}
