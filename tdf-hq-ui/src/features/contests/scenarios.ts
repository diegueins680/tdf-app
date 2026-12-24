export const scenarioFields = {
  tickets:'Entradas previstas', applications:'Inscripciones previstas', sponsor_minor:'Auspicio proyectado en efectivo (centavos)',
  barter_minor:'Canje proyectado (centavos)', early_qty:'Cupo de preventa', general_qty:'Cupo general',
  early_minor:'Precio preventa (centavos)', general_minor:'Precio general (centavos)', last_minor:'Precio final (centavos)',
  registration_minor:'Inscripción por artista (centavos)', cost_per_head:'Costo variable por persona (centavos)',
  fee_bps:'Comisiones y reserva tributaria (puntos básicos)', contingency_bps:'Contingencia sobre costos (puntos básicos)',
};
export type Scenario={name:string}&Record<keyof typeof scenarioFields,number>;
export function evaluate(s:Scenario,capacity:number,reserved:number,fixed:number,additionalIncome:number) {
  const sellable=capacity-reserved;
  function margin(n:number){
    const early=Math.min(n,s.early_qty),general=Math.min(n-early,s.general_qty);
    const box=early*s.early_minor+general*s.general_minor+(n-early-general)*s.last_minor;
    const gross=box+s.applications*s.registration_minor;
    return gross-Math.round(gross*s.fee_bps/10000)+s.sponsor_minor+Math.min(fixed,s.barter_minor)+additionalIncome
      -fixed-Math.round(fixed*s.contingency_bps/10000)-(n+reserved)*s.cost_per_head;
  }
  // Piecewise affine prices. Search each tier separately, including decreasing-price tiers.
  let start=0,breakEven:number|null=null;
  for(const end of [Math.min(sellable,s.early_qty),Math.min(sellable,s.early_qty+s.general_qty),sellable]){
    if(margin(start)>=0){breakEven=start;break;}
    if(margin(end)>=0){
      let lo=start,hi=end;
      while(lo+1<hi){const mid=Math.floor((lo+hi)/2);if(margin(mid)>=0)hi=mid;else lo=mid;}
      breakEven=hi;break;
    }
    start=end;
  }
  const tickets=Math.min(sellable,s.tickets);
  return {tickets,margin:margin(tickets),breakEven};
}
