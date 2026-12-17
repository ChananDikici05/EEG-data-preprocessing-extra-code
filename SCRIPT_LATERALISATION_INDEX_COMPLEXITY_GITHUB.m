%% ============================================================
%% Lateralisatie Index (LI) per complexity measure
%% SampEn, PermEn, Hurst exponent — frontaal links vs rechts
%% LI = (Left - Right) / (Left + Right)
%%   positief = links-dominant, negatief = rechts-dominant, ~0 = symmetrisch
%% ============================================================

clear; clc;

%% ---- 1. Data inladen ----
file_path = 'Pad naar databestand met de complexiteitsmaten';  
df = readtable(file_path);

%% ---- 2. Kolomparen (measure -> {left_col, right_col}) ----
measures = struct( ...
    'SampEn', {{'SampEN_EC_LEFT_F', 'SampEN_EC_RIGHT_F'}}, ...
    'PermEn', {{'PermEN_EC_LEFT_F', 'PermEN_EC_RIGHT_F'}}, ...
    'Hurst',  {{'Hurst_EC_LEFT_F',  'Hurst_EC_RIGHT_F'}} ...
);

%% ---- 3. LI berekenen per measure ----
measureNames = fieldnames(measures);
for i = 1:numel(measureNames)
    m = measureNames{i};
    cols = measures.(m);
    L = df.(cols{1});
    R = df.(cols{2});
    li_col = ['LI_' m '_F'];
    df.(li_col) = (L - R) ./ (L + R);
end

%% ---- 4. Overzicht ----
li_cols = strcat('LI_', measureNames, '_F');
summary(df(:, li_cols))

%% ---- 5. Wegschrijven ----
writetable(df, 'Pad naar de map voor uitkomsten');
%%writetable(df, 'lateralisatie_index_output.xlsx');