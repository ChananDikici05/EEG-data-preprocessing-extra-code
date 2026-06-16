%% SCRIPT_SPLIT_EO_EC.m
% Knipt EO en EC blokken uit op basis van blokmarkers en plakt ze samen
% 
% Vereist markers: EO_start_1, EO_start_2, EC_start_1, EC_start_2, EC_stop
%
% Output:
%   bestand_EO.set  → EO blok 1 + EO blok 2 aan elkaar
%   bestand_EC.set  → EC blok 1 + EC blok 2 aan elkaar

%% CONFIG — pas aan
bestand_in  = 'Naam Bestand na RELAX na Blokmarkering';
pad_in      = 'Locatie Bestand na RELAX na Blokmarkering';

pad_uit     = 'Locatie Bestanden na Split';

bestand_EO  = 'Naam EO Bestand na Split';
bestand_EC  = 'Naam EC Bestand na Split';

%% Laad data
fprintf('\nLaden: %s\n', bestand_in)
EEG = pop_loadset(bestand_in, pad_in);
EEG = eeg_checkset(EEG);

%% Zoek blokmarkers op
marker_types = {EEG.event.type};
marker_lats  = [EEG.event.latency];

% Haal latencies op van de 5 blokmarkers
lat_EO1_start = marker_lats(strcmp(marker_types, 'EO_start_1'));
lat_EC1_start = marker_lats(strcmp(marker_types, 'EC_start_1'));
lat_EO2_start = marker_lats(strcmp(marker_types, 'EO_start_2'));
lat_EC2_start = marker_lats(strcmp(marker_types, 'EC_start_2'));
lat_EC_stop   = marker_lats(strcmp(marker_types, 'EC_stop'));

% Check of alle markers gevonden zijn
if isempty(lat_EO1_start); error('EO_start_1 niet gevonden!'); end
if isempty(lat_EC1_start); error('EC_start_1 niet gevonden!'); end
if isempty(lat_EO2_start); error('EO_start_2 niet gevonden!'); end
if isempty(lat_EC2_start); error('EC_start_2 niet gevonden!'); end
if isempty(lat_EC_stop);   error('EC_stop niet gevonden!');    end

% Converteer naar seconden
srate = EEG.srate;
t_EO1_start = (lat_EO1_start - 1) / srate;
t_EC1_start = (lat_EC1_start - 1) / srate;
t_EO2_start = (lat_EO2_start - 1) / srate;
t_EC2_start = (lat_EC2_start - 1) / srate;
t_EC_stop   = (lat_EC_stop   - 1) / srate;

fprintf('\nBlokken gevonden:\n')
fprintf('  EO blok 1: %.2f sec  →  %.2f sec  (%.1f sec)\n', t_EO1_start, t_EC1_start, t_EC1_start - t_EO1_start)
fprintf('  EC blok 1: %.2f sec  →  %.2f sec  (%.1f sec)\n', t_EC1_start, t_EO2_start, t_EO2_start - t_EC1_start)
fprintf('  EO blok 2: %.2f sec  →  %.2f sec  (%.1f sec)\n', t_EO2_start, t_EC2_start, t_EC2_start - t_EO2_start)
fprintf('  EC blok 2: %.2f sec  →  %.2f sec  (%.1f sec)\n', t_EC2_start, t_EC_stop,   t_EC_stop   - t_EC2_start)

%% Knip blokken uit
fprintf('\nBlokken uitknippen...\n')

EO_blok1 = pop_select(EEG, 'time', [t_EO1_start, t_EC1_start]);
EO_blok2 = pop_select(EEG, 'time', [t_EO2_start, t_EC2_start]);
EC_blok1 = pop_select(EEG, 'time', [t_EC1_start, t_EO2_start]);
EC_blok2 = pop_select(EEG, 'time', [t_EC2_start, t_EC_stop]);

fprintf('  EO blok 1: %.1f sec\n', EO_blok1.times(end)/1000)
fprintf('  EO blok 2: %.1f sec\n', EO_blok2.times(end)/1000)
fprintf('  EC blok 1: %.1f sec\n', EC_blok1.times(end)/1000)
fprintf('  EC blok 2: %.1f sec\n', EC_blok2.times(end)/1000)

%% Plak samen
fprintf('\nSamenplakken...\n')

EEG_EO = pop_mergeset(EO_blok1, EO_blok2);
EEG_EC = pop_mergeset(EC_blok1, EC_blok2);

EEG_EO = eeg_checkset(EEG_EO);
EEG_EC = eeg_checkset(EEG_EC);

fprintf('  EO totaal: %.1f sec\n', EEG_EO.times(end)/1000)
fprintf('  EC totaal: %.1f sec\n', EEG_EC.times(end)/1000)

%% Check markers in beide bestanden
blok_markers = {'EO_start_1', 'EO_start_2', 'EC_start_1', 'EC_start_2', 'EC_stop'};

fprintf('\nMarkers in EO bestand:\n')
for i = 1:length(EEG_EO.event)
    if ismember(EEG_EO.event(i).type, blok_markers)
        fprintf('  %s  op t = %.2f sec\n', EEG_EO.event(i).type, (EEG_EO.event(i).latency-1)/EEG_EO.srate)
    end
end

fprintf('\nMarkers in EC bestand:\n')
for i = 1:length(EEG_EC.event)
    if ismember(EEG_EC.event(i).type, blok_markers)
        fprintf('  %s  op t = %.2f sec\n', EEG_EC.event(i).type, (EEG_EC.event(i).latency-1)/EEG_EC.srate)
    end
end

%% Opslaan
if ~exist(pad_uit, 'dir')
    mkdir(pad_uit)
end

fprintf('\nOpslaan...\n')
EEG_EO = pop_saveset(EEG_EO, 'filename', bestand_EO, 'filepath', pad_uit);
EEG_EC = pop_saveset(EEG_EC, 'filename', bestand_EC, 'filepath', pad_uit);

fprintf('\n========== KLAAR ==========\n')
fprintf('EO bestand: %s\n', bestand_EO)
fprintf('EC bestand: %s\n', bestand_EC)
fprintf('Opgeslagen in: %s\n', pad_uit)
fprintf('===========================\n')