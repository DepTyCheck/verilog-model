-- Seed: 4742490880430203649,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity xwxrgn is
  port (ye : linkage std_logic; unuoxwcdy : buffer time; iubgdpyirz : inout real);
end xwxrgn;

architecture anrkzxndd of xwxrgn is
  
begin
  -- Single-driven assignments
  iubgdpyirz <= iubgdpyirz;
  unuoxwcdy <= unuoxwcdy;
end anrkzxndd;

library ieee;
use ieee.std_logic_1164.all;

entity acn is
  port (q : linkage integer; sbnjog : inout integer_vector(4 to 2); ymcz : out boolean; sdkmictp : buffer std_logic);
end acn;

architecture uiwzi of acn is
  
begin
  -- Single-driven assignments
  sbnjog <= (others => 0);
  ymcz <= ymcz;
  
  -- Multi-driven assignments
  sdkmictp <= sdkmictp;
end uiwzi;

library ieee;
use ieee.std_logic_1164.all;

entity ryfhaq is
  port (lfzxdy : out integer; elxiswnvkk : out real; bkrzl : out std_logic; gcyw : inout real);
end ryfhaq;

library ieee;
use ieee.std_logic_1164.all;

architecture vyaknvdesn of ryfhaq is
  signal xxbmdckjz : time;
  signal ztjh : std_logic;
  signal zyicusrq : real;
  signal rnbfryoe : time;
  signal bzolcpd : std_logic;
  signal tgta : time;
  signal mwbd : std_logic;
  signal lxynvz : std_logic;
  signal qkeqo : boolean;
  signal mwoblidh : integer_vector(4 to 2);
  signal lpufsjq : integer;
begin
  s : entity work.acn
    port map (q => lpufsjq, sbnjog => mwoblidh, ymcz => qkeqo, sdkmictp => lxynvz);
  p : entity work.xwxrgn
    port map (ye => mwbd, unuoxwcdy => tgta, iubgdpyirz => gcyw);
  gyelckuxp : entity work.xwxrgn
    port map (ye => bzolcpd, unuoxwcdy => rnbfryoe, iubgdpyirz => zyicusrq);
  zkdhpkcxm : entity work.xwxrgn
    port map (ye => ztjh, unuoxwcdy => xxbmdckjz, iubgdpyirz => elxiswnvkk);
  
  -- Single-driven assignments
  lfzxdy <= 8#6#;
  
  -- Multi-driven assignments
  bkrzl <= 'X';
  bzolcpd <= 'U';
end vyaknvdesn;



-- Seed after: 2660677354726060454,14900487057628503029
