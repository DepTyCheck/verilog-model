-- Seed: 1749387839132749524,17697310114287463407

entity mrvnpl is
  port (ejk : out character; irtbzjeon : in boolean);
end mrvnpl;

architecture fzkrol of mrvnpl is
  
begin
  -- Single-driven assignments
  ejk <= 'o';
end fzkrol;

entity dcsofozhum is
  port (efopp : in time; jveiagnq : buffer time);
end dcsofozhum;

architecture wcjddacs of dcsofozhum is
  signal jbjfpxbu : boolean;
  signal u : character;
  signal a : boolean;
  signal jzaoecri : character;
  signal fuhywbio : character;
  signal mseik : boolean;
  signal bcxfiv : character;
begin
  hf : entity work.mrvnpl
    port map (ejk => bcxfiv, irtbzjeon => mseik);
  tqmhcxxc : entity work.mrvnpl
    port map (ejk => fuhywbio, irtbzjeon => mseik);
  lipkptcgrm : entity work.mrvnpl
    port map (ejk => jzaoecri, irtbzjeon => a);
  mcabu : entity work.mrvnpl
    port map (ejk => u, irtbzjeon => jbjfpxbu);
  
  -- Single-driven assignments
  jbjfpxbu <= FALSE;
  a <= TRUE;
  mseik <= mseik;
  jveiagnq <= jveiagnq;
end wcjddacs;



-- Seed after: 7192351087588202633,17697310114287463407
