-- Seed: 121096648977986630,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity lttns is
  port (tkhqqumgem : inout severity_level; jyd : out std_logic);
end lttns;

architecture zteqpyoih of lttns is
  
begin
  -- Single-driven assignments
  tkhqqumgem <= tkhqqumgem;
  
  -- Multi-driven assignments
  jyd <= '-';
  jyd <= '1';
end zteqpyoih;

entity sdcyxlhu is
  port (hxz : in real);
end sdcyxlhu;

library ieee;
use ieee.std_logic_1164.all;

architecture c of sdcyxlhu is
  signal fpniqxi : severity_level;
  signal gwxjabqixc : std_logic;
  signal wczwm : severity_level;
  signal tuaxbieyfe : std_logic;
  signal lxmttxivb : severity_level;
  signal te : std_logic;
  signal oqgdhqfody : severity_level;
begin
  xfn : entity work.lttns
    port map (tkhqqumgem => oqgdhqfody, jyd => te);
  x : entity work.lttns
    port map (tkhqqumgem => lxmttxivb, jyd => tuaxbieyfe);
  zyqwer : entity work.lttns
    port map (tkhqqumgem => wczwm, jyd => gwxjabqixc);
  guq : entity work.lttns
    port map (tkhqqumgem => fpniqxi, jyd => gwxjabqixc);
  
  -- Multi-driven assignments
  te <= gwxjabqixc;
  tuaxbieyfe <= te;
end c;

library ieee;
use ieee.std_logic_1164.all;

entity ikuwisuy is
  port (zucysuoo : buffer std_logic; jcbtnsaa : linkage time; nwsuojpq : linkage std_logic);
end ikuwisuy;

architecture mprhynvfby of ikuwisuy is
  
begin
  -- Multi-driven assignments
  zucysuoo <= 'X';
end mprhynvfby;

library ieee;
use ieee.std_logic_1164.all;

entity rwfn is
  port (zgujf : in real; zarpfaiu : in time; yxovhgja : out time; sm : out std_logic);
end rwfn;

library ieee;
use ieee.std_logic_1164.all;

architecture yeazo of rwfn is
  signal vbvx : real;
  signal mkvkr : severity_level;
  signal ityfpjphw : std_logic;
  signal tchswrvjhb : time;
  signal sckbuw : std_logic;
begin
  zsjnr : entity work.ikuwisuy
    port map (zucysuoo => sckbuw, jcbtnsaa => tchswrvjhb, nwsuojpq => ityfpjphw);
  qxyoct : entity work.lttns
    port map (tkhqqumgem => mkvkr, jyd => ityfpjphw);
  rqpc : entity work.ikuwisuy
    port map (zucysuoo => sm, jcbtnsaa => yxovhgja, nwsuojpq => sm);
  hcgsbv : entity work.sdcyxlhu
    port map (hxz => vbvx);
  
  -- Single-driven assignments
  vbvx <= zgujf;
  
  -- Multi-driven assignments
  sckbuw <= 'H';
  ityfpjphw <= sm;
  sm <= sm;
  sckbuw <= 'X';
end yeazo;



-- Seed after: 7272438493381923354,2367547912866441307
