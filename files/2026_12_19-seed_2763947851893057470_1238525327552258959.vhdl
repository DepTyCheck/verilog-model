-- Seed: 2763947851893057470,1238525327552258959

entity lqzytr is
  port (cn : linkage time);
end lqzytr;

architecture l of lqzytr is
  
begin
  
end l;

entity lihcstepht is
  port (ihaigqxwcn : inout time);
end lihcstepht;

architecture xutuqin of lihcstepht is
  
begin
  vq : entity work.lqzytr
    port map (cn => ihaigqxwcn);
end xutuqin;

library ieee;
use ieee.std_logic_1164.all;

entity e is
  port (hroemdb : linkage std_logic_vector(4 downto 1); c : in time; xgrqufzfyw : out real; qstyfmt : in real);
end e;

architecture ddeymh of e is
  signal jkdhmn : time;
  signal ljpnvbd : time;
  signal kuknpdrppj : time;
  signal t : time;
begin
  v : entity work.lihcstepht
    port map (ihaigqxwcn => t);
  kkcihu : entity work.lqzytr
    port map (cn => kuknpdrppj);
  adsiju : entity work.lqzytr
    port map (cn => ljpnvbd);
  o : entity work.lihcstepht
    port map (ihaigqxwcn => jkdhmn);
  
  -- Single-driven assignments
  xgrqufzfyw <= qstyfmt;
end ddeymh;

entity nzvygtftop is
  port (kyimhz : inout integer_vector(3 to 4));
end nzvygtftop;

library ieee;
use ieee.std_logic_1164.all;

architecture ttvilv of nzvygtftop is
  signal ilwgv : time;
  signal nwrfg : real;
  signal lfscmm : real;
  signal np : std_logic_vector(4 downto 1);
  signal ijatrnqgrg : time;
begin
  fgawupem : entity work.lqzytr
    port map (cn => ijatrnqgrg);
  czhe : entity work.e
    port map (hroemdb => np, c => ijatrnqgrg, xgrqufzfyw => lfscmm, qstyfmt => nwrfg);
  gprgsdldu : entity work.lqzytr
    port map (cn => ilwgv);
  
  -- Multi-driven assignments
  np <= np;
  np <= "LLUU";
  np <= np;
  np <= np;
end ttvilv;



-- Seed after: 5734665430158844418,1238525327552258959
