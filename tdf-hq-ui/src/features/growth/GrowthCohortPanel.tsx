import { useRef, useState, type ChangeEvent } from 'react';
import { Alert, Button, Paper, Stack, Table, TableBody, TableCell, TableHead, TableRow, Typography } from '@mui/material';
import { MAX_GROWTH_REPORT_BYTES, parseGrowthCohortReport, type GrowthCohortReport } from './growthCohortReport';

export default function GrowthCohortPanel() {
  const [report, setReport] = useState<GrowthCohortReport | null>(null);
  const [error, setError] = useState(false);
  const sequence = useRef(0);
  const clear = () => { sequence.current += 1; setReport(null); setError(false); };
  const load = async (event: ChangeEvent<HTMLInputElement>) => {
    const file = event.currentTarget.files?.[0];
    event.currentTarget.value = '';
    if (!file) return;
    const request = ++sequence.current;
    setReport(null);
    setError(false);
    try {
      if (file.size > MAX_GROWTH_REPORT_BYTES) throw new Error('Report too large');
      const parsed = parseGrowthCohortReport(await file.text());
      if (sequence.current === request) setReport(parsed);
    } catch {
      if (sequence.current === request) setError(true);
    }
  };
  return <Paper component="section" aria-labelledby="growth-cohort-heading" sx={{ p: 2 }}>
    <Stack spacing={2}>
      <Typography id="growth-cohort-heading" variant="h6">Inteligencia de crecimiento · Activación por cohortes</Typography>
      <Typography variant="body2" color="text.secondary">
        Importa el resumen agregado v2 generado por la herramienta semanal autorizada. El archivo se procesa localmente, no se sube ni se guarda.
      </Typography>
      <Stack direction="row" gap={1} flexWrap="wrap">
        <Button component="label" variant="outlined">Cargar resumen JSON
          <input type="file" hidden accept=".json,application/json" onChange={(event: ChangeEvent<HTMLInputElement>) => void load(event)} />
        </Button>
        <Button onClick={clear}>Limpiar informe</Button>
      </Stack>
      {error && <Alert severity="error" role="alert">Informe no válido. Usa únicamente el resumen agregado v2, sin datos personales.</Alert>}
      {!report && !error && <Alert severity="info">No hay datos cargados. No se muestran valores estimados ni ceros ficticios.</Alert>}
      {report && <>
        <Alert severity="warning">Datos de exportación suministrada, no verificados independientemente. El informe busca hitos en siete días. El registro de bienvenida solo reconoce acciones de las primeras 24 horas, como guardar un evento. Confirmar asistencia se mide por separado.</Alert>
        <Typography variant="body2">Corte UTC: {report.cutoff_utc} · Recopilado: {report.collected_at}</Typography>
        <BoxTable report={report} />
        <Typography fontWeight={700}>Cambio en hitos de bienvenida: {report.activation_change_percentage_points === null ? 'No disponible' : report.activation_change_percentage_points.toLocaleString('es-EC') + ' pp'}</Typography>
        <Typography variant="body2" color="text.secondary">
          Retención D7, usuarios humanos verificados, actividad semanal, conversiones de campaña y coeficiente viral: no disponibles.
        </Typography>
      </>}
    </Stack>
  </Paper>;
}

function BoxTable({ report }: { report: GrowthCohortReport }) {
  return <Stack sx={{ overflowX: 'auto' }}><Table size="small" aria-label="Cohortes maduras de activación">
    <TableHead><TableRow><TableCell>Cohorte (UTC)</TableCell><TableCell align="right">Registros observados</TableCell><TableCell align="right">Hito de bienvenida</TableCell><TableCell align="right">Activación</TableCell></TableRow></TableHead>
    <TableBody>{(['current', 'previous'] as const).map((key) => {
      const v = report.cohorts[key];
      return <TableRow key={key}><TableCell>{key === 'current' ? 'Actual' : 'Anterior'} · {v.start_utc.slice(0, 10)} – {v.end_utc.slice(0, 10)}</TableCell>
        <TableCell align="right">{v.recorded_signups}</TableCell><TableCell align="right">{v.recorded_first_values_within_7d}</TableCell>
        <TableCell align="right">{v.activation_percent === null ? 'No disponible' : v.activation_percent.toLocaleString('es-EC') + '%'}</TableCell></TableRow>;
    })}</TableBody>
  </Table></Stack>;
}
