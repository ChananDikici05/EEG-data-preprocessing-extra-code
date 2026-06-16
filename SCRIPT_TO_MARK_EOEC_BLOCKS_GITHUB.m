%% SCRIPT_ADD_BLOCK_MARKERS.m
% Voegt blokmarkers toe op basis van EO/EC overgangsmarkers
% en verwijdert daarna de oude EO_1, EO_2... EC_1, EC_2... markers
%
% Verwachte blokstructuur:
%   EO blok 1 → EC blok 1 → EO blok 2 → EC blok 2
%
% Nieuwe markers:
%   EO_start_1 = begin eerste EO blok
%   EC_start_1 = begin eerste EC blok
%   EO_start_2 = begin tweede EO blok
%   EC_start_2 = begin tweede EC blok
%   EC_stop    = einde tweede EC blok

%% CONFIG
bestand_in   = 'Naam Bestand na RELAX';   % pas aan
pad_in       = 'Locatie Bestand na RELAX';

bestand_uit  = 'Naam Bestand na Blokmarkering';  % pas aan
pad_uit      = 'Locatie Bestand na Blokmarkering';

%% Laad data
fprintf('\nLaden: %s\n', bestand_in)
EEG = pop_loadset(bestand_in, pad_in);
EEG = eeg_checkset(EEG);

%% Zoek EO en EC markers op en sorteer op tijd
EO_idx = find(strncmp({EEG.event.type}, 'EO_', 3));
EC_idx = find(strncmp({EEG.event.type}, 'EC_', 3));

if isempty(EO_idx)
    error('Geen EO_ markers gevonden in het bestand!')
end
if isempty(EC_idx)
    error('Geen EC_ markers gevonden in het bestand!')
end

% Sorteer op latency
EO_latencies = sort([EEG.event(EO_idx).latency]);
EC_latencies = sort([EEG.event(EC_idx).latency]);

fprintf('EO markers gevonden: %d\n', length(EO_latencies))
fprintf('EC markers gevonden: %d\n', length(EC_latencies))

%% Bepaal blokovergangen
% Begin eerste EO blok = eerste EO marker
lat_EO_start_1 = EO_latencies(1);

% Begin eerste EC blok = eerste EC marker
lat_EC_start_1 = EC_latencies(1);

% Begin tweede EO blok = eerste EO marker ná eerste EC blok
EO_na_EC1 = EO_latencies(EO_latencies > lat_EC_start_1);
if isempty(EO_na_EC1)
    error('Geen tweede EO blok gevonden na het eerste EC blok!')
end
lat_EO_start_2 = EO_na_EC1(1);

% Begin tweede EC blok = eerste EC marker ná tweede EO blok
EC_na_EO2 = EC_latencies(EC_latencies > lat_EO_start_2);
if isempty(EC_na_EO2)
    error('Geen tweede EC blok gevonden na het tweede EO blok!')
end
lat_EC_start_2 = EC_na_EO2(1);

% Einde tweede EC blok = laatste EC marker
lat_EC_stop = EC_latencies(end);

%% Maak nieuwe markers
template = EEG.event(1);
nieuwe_namen     = {'EO_start_1', 'EC_start_1', 'EO_start_2', 'EC_start_2', 'EC_stop'};
nieuwe_latencies = [lat_EO_start_1, lat_EC_start_1, lat_EO_start_2, lat_EC_start_2, lat_EC_stop];

new_events = struct([]);
for i = 1:length(nieuwe_namen)
    e = template;
    e.type    = nieuwe_namen{i};
    e.latency = nieuwe_latencies(i);
    if isempty(new_events)
        new_events = e;
    else
        new_events(end+1) = e;
    end
end

%% Voeg toe aan EEG
EEG.event = [EEG.event, new_events];

%% Verwijder oude EO_1, EO_2... en EC_1, EC_2... markers
oud_idx = find(strncmp({EEG.event.type}, 'EO_', 3) | strncmp({EEG.event.type}, 'EC_', 3));

% Zorg dat we de nieuwe markers NIET verwijderen
nieuwe_types = {'EO_start_1', 'EC_start_1', 'EO_start_2', 'EC_start_2', 'EC_stop'};
is_nieuw = ismember({EEG.event(oud_idx).type}, nieuwe_types);
oud_idx(is_nieuw) = [];

EEG.event(oud_idx) = [];
fprintf('Oude EO/EC markers verwijderd: %d\n', length(oud_idx))

%% Sorteer op tijd en check
[~, sort_idx] = sort([EEG.event.latency]);
EEG.event = EEG.event(sort_idx);
EEG = eeg_checkset(EEG, 'eventconsistency');

%% Samenvatting
fprintf('\n========== NIEUWE MARKERS ==========\n')
for i = 1:length(EEG.event)
    if ismember(EEG.event(i).type, nieuwe_types)
        fprintf('  %s  op t = %.2f sec\n', EEG.event(i).type, (EEG.event(i).latency - 1) / EEG.srate)
    end
end
fprintf('=====================================\n\n')
fprintf('Totaal markers over: %d\n', length(EEG.event))

%% Opslaan
if ~exist(pad_uit, 'dir')
    mkdir(pad_uit)
end
EEG = pop_saveset(EEG, 'filename', 'Naam Bestand na Blokmarkering', ...
    'filepath', 'Locatie Bestand na Blokmarkering');