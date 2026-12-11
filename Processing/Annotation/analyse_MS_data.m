%%  ----------------------  PRESS F5 TO RUN THE ANALYSIS AND/OR VIEW THE MASS SPECTROMETRY DATA  ----------------------  












% (re)set general variables
clc
clear all
close all force

global MS MS_data MS_data_raw MS_metadata R_group RT_database internal_standards
global n_sample param adduct
global database_dir data_dir RT_database_dir pipeline_dir
global mass stable_isotopes periodic_table
global graph
global n_fig
n_fig=0;
n_sample=0;
param=struct;



%-----------------------------------------------------------------------------------------------------------------
% Set the MS pipeline directory or leave empty if the pipeline folder is already in the current matlab path
%-----------------------------------------------------------------------------------------------------------------

%pipeline_dir=pwd;
%pipeline_dir='Z:/GMZ Tandem ms biochemie/MATLAB/MS_pipeline/current_version';
pipeline_dir='G:/divg/GMZ Tandem ms biochemie/MATLAB/MS_pipeline/current_version';


%-----------------------------------------------------------------------------------------------------------------
% Set the MS database, RT_database and data directory
%-----------------------------------------------------------------------------------------------------------------

database_dir='G:/divg/GMZ Tandem ms biochemie/MATLAB/MS_database/current_version';
%database_dir='E:/data/mass_spectrometry/MS_database';
%database_dir='/media/jbvanklinken/Vol2/data/mass_spectrometry/MS_database';

RT_database_dir='G:/divg/GMZ Tandem ms biochemie/MATLAB/RT_database';
%RT_database_dir='G:/divg/GMZ Tandem ms biochemie/MATLAB/RT_database/March2022';
%RT_database_dir='E:/data/mass_spectrometry/RT_database';

data_dir=pwd; % data_dir is equal to the current directory if analyse_MS_data.m was opened by double-clicking in windows explorer
%data_dir='E:/data/mass_spectrometry/MS_studies';





% Check correctness of all directories
if (exist('Z:/GMZ Tandem ms biochemie')~=0)&(exist('G:/divg/GMZ Tandem ms biochemie')==0)
    % rename dirs if G:/divg is called Z:/
    pipeline_dir=regexprep(pipeline_dir,'G:/divg','Z:');
    database_dir=regexprep(database_dir,'G:/divg','Z:');
    RT_database_dir=regexprep(RT_database_dir,'G:/divg','Z:');
end;
while (pipeline_dir(end)=='/')|(pipeline_dir(end)=='\')|(pipeline_dir(end)==' '), pipeline_dir(end)=''; end;
while (data_dir(end)=='/')|(data_dir(end)=='\')|(data_dir(end)==' '), data_dir(end)=''; end;
while (database_dir(end)=='/')|(database_dir(end)=='\')|(database_dir(end)==' '), database_dir(end)=''; end;
while (RT_database_dir(end)=='/')|(RT_database_dir(end)=='\')|(RT_database_dir(end)==' '), RT_database_dir(end)=''; end;
if exist(pipeline_dir,'dir')
    if (exist([pipeline_dir,'/MS_analysis.m'])==2)&(exist([pipeline_dir,'/MS_viewer.m'])==2)
        addpath(pipeline_dir);
    else
        error(['The MS pipeline directory "',pipeline_dir,'" is invalid: it does not contain the expected script files . . .'])
    end;
elseif sum(pipeline_dir~=' ')==0
    if (exist('MS_analysis.m')~=2)|(exist('MS_viewer.m')~=2)
        error(['Cannot find the proper pipeline directory within the current matlab path . . .'])
    end;
elseif (exist('MS_analysis.m')~=2)|(exist('MS_viewer.m')~=2)
    error(['The MS pipeline directory "',pipeline_dir,'" does not exist and the pipeline directory cannot be found within the current matlab path . . .'])    
end;
if exist(database_dir,'dir')
    if (exist([database_dir,'/internal_standards_all.tsv'],'file')==0)|(exist([database_dir,'/stable_isotopes.tsv'],'file')==0)
        error(['The MS database directory "',database_dir,'" is invalid: it does not contain the expected database files . . .'])
    end;
else
    error(['The MS database directory "',database_dir,'" does not exist . . .'])    
end;
if exist(RT_database_dir,'dir')==0
    error(['The RT database directory "',RT_database_dir,'" does not exist . . .'])    
end;
if exist(data_dir,'dir')==0
    error(['The data directory "',data_dir,'" does not exist . . .'])    
end;





%% IMPORT DATA

%-----------------------------------------------------------------------------------------------------------------
% First import general database files and the compound database
%-----------------------------------------------------------------------------------------------------------------
MS_analysis('import_param')
MS_analysis('import_stable_isotopes','stable_isotopes.tsv');
MS_analysis('import_R_group');
e=MS_analysis('set_param','R_group.FA.range',[8,42;0,8]);

MS_analysis('import_adducts',{...
    '0_pos','0_neg','0_pos2','0_neg2','0_pos3','0_neg3','0_pos4','0_neg4','NH3_pos','NH3_pos2','HCl_neg','CH2O2_neg','Na_pos','K_pos',...
    '0-H2O_pos','0-H2O_neg','Na_neg','Li_pos','Ca_pos2','Mg_pos2',...
    });
% Adduct list can be extended by using the following format:
%  adduct neutral chemical formula with '0' (zero) for empty, 
%  '-' (minus) loss neutral chemical formula (optional)
%  '_' (underscore) 'pos' or 'neg' and the number to denote the charge 

if false % switch to load previously saved data (true) or to import the raw data (false) 
    % load previously saved MS database
    MS_analysis('load_MS','MS.mat')
else
    % import MS database and save
    MS_analysis('import_MS_database','lipids.tsv');
    MS_analysis('save_MS','MS.mat')
    disp('MS database has been saved; please change the corresponding "if" condition into "true" to prevent your changes from being accidentally overwritten . . .')
end;


%-----------------------------------------------------------------------------------------------------------------
% Second, import the study specific metadata and data
%-----------------------------------------------------------------------------------------------------------------
if false % switch to load previously saved data (true) or to import the raw data (false)
    % load previously saved metadata
    MS_analysis('load_MS_metadata','MS_metadata.mat')
else
    % import MS metadata and save; subsequently check MS_data and import group info
    MS_analysis('import_MS_metadata',{'NP','RP'})
    MS_analysis('save_MS_metadata','MS_metadata.mat')
    MS_analysis('check_MS_metadata')
    disp('MS metadata has been saved; please change the corresponding "if" condition into "true" to prevent your changes from being accidentally overwritten . . .')
end;


% add info about labelling strategy if applicable
if ~isempty(strfind(data_dir,'Knottnerus_D9_oleate_labelled_lipidomics'))
    MS_analysis('add_label_info','FA_D9');      
elseif ~isempty(strfind(data_dir,'Mooyer_D6_phytanate'))
    MS_analysis('add_label_info','FA_D6'); 
end;


if false % switch to load previously saved data (true) or to import the raw data (false)
    % load previously saved data
    MS_analysis('load_MS_data','MS_data.mat')
else
    % import the grouped peaklist and save
    MS_analysis('import_XCMS_grouped_peaklist','peakgrouplist_*.*')
    %MS_analysis('import_grouped_peaklist',{'NP','RP'})
    MS_analysis('save_MS_data','MS_data.mat')
    disp('MS data has been saved; please change the corresponding "if" condition into "true" to prevent your changes from being accidentally overwritten . . .')
end;

% import internal standards and RT databases
MS_analysis('import_IS','internal_standards.tsv')
MS_analysis('import_RT_database','lipidomics_*.tsv');











%% OPEN VIEWER AND ANNOTATION WINDOW
% In case you accidentally close a window during a session you can select the following 6 lines and press F9 to resume the session,
% or, you can save all your data and press F5 to rerun the whole script
close all force
graph=struct;
MS_viewer
MS_viewer('MS_annotation')
if isfield(MS_metadata,'group'), MS_viewer('MS_statistics'); end;
MS_viewer('fit_to_screen')
MS_viewer('MS_viewer_menu_clicked','vis.axes2')             % uncomment to switch the mz and RT axis by default
MS_viewer('MS_viewer_menu_clicked','vis.compound_labels')   % uncomment to show compound labels by default

%MS_viewer('update_variable','MS_viewer.Color.candidate_peak',[0.9,0,0])   % uncomment any of these lines to overwrite default colors
%MS_viewer('update_variable','MS_viewer.Color.annotated_peak',[0,0.8,0])  
%MS_viewer('update_variable','MS_viewer.Color.assigned_peak',[0.9,0,0.9])  
%MS_viewer('update_variable','MS_viewer.Color.data_grid',[0,0.8,0;0,0.8,0;0,0.6,0.3;0.15,0.79,0.66])  
%MS_viewer('update_variable','MS_viewer.Color.database_grid',[0.7,0.6,1])  




%% OPERATIONS THAT CAN BE EXECUTED DURING A SESSION
return
if 1==0
    % Select the following 3 lines and press F9 to save the current annotation and pattern analysis results. 
    % !PLEASE NOTE THAT EXISTING MS_data.mat, MS_metadata.mat and MS.mat FILES WILL BE AUTOMATICALLY OVERWRITTEN IF YOU DON'T CHANGE THE FILENAME IN THE SECOND POSITION!
    MS_analysis('save_MS','MS.mat')        
    MS_analysis('save_MS_data','MS_data.mat')    
    MS_analysis('save_MS_metadata','MS_metadata.mat')
end;
if 1==0
    % Select the following line and press F9 to export the current annotation in TSV format such that it can be imported in the Shiny pipeline
    MS_analysis('export_annotation_tsv')
end;
if 1==0
    % Select the following line and press F9 to export the normalized intensities of the annotated data
    MS_analysis('export_MS_data')
end;
if 1==0
    % Select the following line and press F9 to (re)do pattern analysis. 
    % You can save the results of pattern analysis by saving MS, MS_data and MS_metadata as described before.
    MS_analysis('pattern_analysis','pattern_definitions.tsv')
end
if 1==0
    % Select the following line and press F9 to (re)import the internal standards. If for a compound multiple internal standards have been included, 
    % the compound intensities will be normalized to the internal standard that first occurs in this list. So by reordering the lines in the
    % internal_standards.tsv file in the study specific DATA directory (!not the database directory!) the preferred internal standard can be selected 
    % for a compound.
    MS_analysis('import_IS','internal_standards.tsv')
end;

MS_viewer('update_compound','X1','C8H16O8','',{'`X1','','',''})






