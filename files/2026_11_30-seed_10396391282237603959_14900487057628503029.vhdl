-- Seed: 10396391282237603959,14900487057628503029

entity orecosze is
  port (b : out real; sxzhs : buffer time; vuc : in boolean_vector(3 to 3));
end orecosze;

architecture mlwvhtysvy of orecosze is
  
begin
  
end mlwvhtysvy;

entity hhebky is
  port (kdmmnldgs : inout boolean; lajvbr : buffer real; geutcuuev : linkage integer);
end hhebky;

architecture rg of hhebky is
  signal jdaokps : time;
  signal gdhcfq : boolean_vector(3 to 3);
  signal rapuarjd : time;
  signal ytsekb : real;
  signal mwvyd : boolean_vector(3 to 3);
  signal gjhkqk : time;
  signal mixkvqbjx : real;
  signal hazewhdp : boolean_vector(3 to 3);
  signal pjkrhui : time;
  signal pdbwbsrgg : real;
begin
  j : entity work.orecosze
    port map (b => pdbwbsrgg, sxzhs => pjkrhui, vuc => hazewhdp);
  snharyno : entity work.orecosze
    port map (b => mixkvqbjx, sxzhs => gjhkqk, vuc => mwvyd);
  vzhtmddec : entity work.orecosze
    port map (b => ytsekb, sxzhs => rapuarjd, vuc => gdhcfq);
  vlypgqfqyk : entity work.orecosze
    port map (b => lajvbr, sxzhs => jdaokps, vuc => gdhcfq);
end rg;

library ieee;
use ieee.std_logic_1164.all;

entity oe is
  port (xax : out std_logic; ejwhapuueo : in character);
end oe;

architecture zc of oe is
  signal jcngnhvp : boolean_vector(3 to 3);
  signal jw : time;
  signal wkhhg : real;
  signal hx : boolean_vector(3 to 3);
  signal m : time;
  signal hl : real;
  signal mulpdp : boolean_vector(3 to 3);
  signal olybgvm : time;
  signal nxhmxsz : real;
  signal obanoec : integer;
  signal jmvkxy : real;
  signal gcr : boolean;
begin
  jvskt : entity work.hhebky
    port map (kdmmnldgs => gcr, lajvbr => jmvkxy, geutcuuev => obanoec);
  o : entity work.orecosze
    port map (b => nxhmxsz, sxzhs => olybgvm, vuc => mulpdp);
  eo : entity work.orecosze
    port map (b => hl, sxzhs => m, vuc => hx);
  oa : entity work.orecosze
    port map (b => wkhhg, sxzhs => jw, vuc => jcngnhvp);
  
  -- Single-driven assignments
  mulpdp <= mulpdp;
  jcngnhvp <= jcngnhvp;
  hx <= (others => FALSE);
  
  -- Multi-driven assignments
  xax <= 'H';
  xax <= 'H';
  xax <= xax;
end zc;



-- Seed after: 16406650735483103582,14900487057628503029
