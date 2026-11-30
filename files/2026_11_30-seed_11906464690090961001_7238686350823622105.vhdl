-- Seed: 11906464690090961001,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity i is
  port (qqtp : buffer std_logic_vector(3 to 1); ipfjdj : inout integer; dgys : out std_logic; clzxpumes : out integer);
end i;

architecture rba of i is
  
begin
  -- Single-driven assignments
  ipfjdj <= 2;
  clzxpumes <= clzxpumes;
  
  -- Multi-driven assignments
  dgys <= 'H';
  qqtp <= qqtp;
  dgys <= '0';
end rba;

library ieee;
use ieee.std_logic_1164.all;

entity iul is
  port (pvuk : inout std_logic_vector(3 to 0));
end iul;

library ieee;
use ieee.std_logic_1164.all;

architecture tzvwcdcr of iul is
  signal nbpxextfl : integer;
  signal pn : std_logic;
  signal nfxs : integer;
begin
  v : entity work.i
    port map (qqtp => pvuk, ipfjdj => nfxs, dgys => pn, clzxpumes => nbpxextfl);
end tzvwcdcr;

library ieee;
use ieee.std_logic_1164.all;

entity pcagwsv is
  port (jwq : linkage std_logic);
end pcagwsv;

library ieee;
use ieee.std_logic_1164.all;

architecture fvbqdgzkn of pcagwsv is
  signal uwcykrwsyj : integer;
  signal hm : std_logic;
  signal fzgti : integer;
  signal nwq : integer;
  signal zzywtw : std_logic;
  signal w : integer;
  signal varjphhmkl : std_logic_vector(3 to 0);
begin
  lgvc : entity work.i
    port map (qqtp => varjphhmkl, ipfjdj => w, dgys => zzywtw, clzxpumes => nwq);
  tv : entity work.i
    port map (qqtp => varjphhmkl, ipfjdj => fzgti, dgys => hm, clzxpumes => uwcykrwsyj);
  dwvck : entity work.iul
    port map (pvuk => varjphhmkl);
  
  -- Multi-driven assignments
  hm <= zzywtw;
  hm <= zzywtw;
  varjphhmkl <= varjphhmkl;
  varjphhmkl <= (others => '0');
end fvbqdgzkn;



-- Seed after: 10523831742694773248,7238686350823622105
