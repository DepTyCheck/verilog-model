-- Seed: 4427766855062219610,16975599239068076935

entity iubzqosdi is
  port (qvtyiokx : out time);
end iubzqosdi;

architecture c of iubzqosdi is
  
begin
  
end c;

entity fvhm is
  port (pzddhuhg : buffer time);
end fvhm;

architecture b of fvhm is
  signal vqpv : time;
  signal okmfmhno : time;
  signal whq : time;
begin
  wpryt : entity work.iubzqosdi
    port map (qvtyiokx => whq);
  cwt : entity work.iubzqosdi
    port map (qvtyiokx => okmfmhno);
  hdv : entity work.iubzqosdi
    port map (qvtyiokx => vqpv);
  
  -- Single-driven assignments
  pzddhuhg <= 2#0_1_1.0# fs;
end b;

library ieee;
use ieee.std_logic_1164.all;

entity upgtkko is
  port (inoedhmadf : out real; ztarweavrm : buffer std_logic_vector(0 to 1));
end upgtkko;

architecture dxxnkozrrj of upgtkko is
  signal owrhunkl : time;
  signal po : time;
begin
  g : entity work.fvhm
    port map (pzddhuhg => po);
  oypchmeg : entity work.iubzqosdi
    port map (qvtyiokx => owrhunkl);
  
  -- Single-driven assignments
  inoedhmadf <= 4_2_2.2;
  
  -- Multi-driven assignments
  ztarweavrm <= ('X', 'X');
  ztarweavrm <= "1X";
  ztarweavrm <= ('1', 'X');
  ztarweavrm <= "--";
end dxxnkozrrj;

library ieee;
use ieee.std_logic_1164.all;

entity ye is
  port (uqcfcv : inout std_logic_vector(1 downto 3); irgag : linkage time; m : buffer character; rtephf : out boolean);
end ye;

library ieee;
use ieee.std_logic_1164.all;

architecture ncupejbg of ye is
  signal quilsfp : time;
  signal hiylfbn : time;
  signal scdznqbz : time;
  signal zjdtmgo : std_logic_vector(0 to 1);
  signal rigi : real;
begin
  ckgt : entity work.upgtkko
    port map (inoedhmadf => rigi, ztarweavrm => zjdtmgo);
  axkdzh : entity work.iubzqosdi
    port map (qvtyiokx => scdznqbz);
  bgt : entity work.iubzqosdi
    port map (qvtyiokx => hiylfbn);
  bdeya : entity work.iubzqosdi
    port map (qvtyiokx => quilsfp);
  
  -- Single-driven assignments
  rtephf <= TRUE;
  m <= m;
end ncupejbg;



-- Seed after: 5112201795648725454,16975599239068076935
