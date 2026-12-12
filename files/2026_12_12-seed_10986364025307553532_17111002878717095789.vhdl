-- Seed: 10986364025307553532,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity ulwegvl is
  port (cqigwvh : linkage integer; xxnmaswbxd : linkage std_logic_vector(1 to 3); buldt : linkage real_vector(0 to 0));
end ulwegvl;

architecture m of ulwegvl is
  
begin
  
end m;

library ieee;
use ieee.std_logic_1164.all;

entity fbizxdt is
  port (ysxneouley : linkage std_logic; q : linkage time; ryuedfx : out std_logic_vector(1 downto 3));
end fbizxdt;

architecture axghu of fbizxdt is
  
begin
  -- Multi-driven assignments
  ryuedfx <= ryuedfx;
  ryuedfx <= (others => '0');
end axghu;

entity xmhtxpfvvu is
  port (rw : linkage integer; xkujmalfsk : out time_vector(0 to 2));
end xmhtxpfvvu;

library ieee;
use ieee.std_logic_1164.all;

architecture ekopvonsh of xmhtxpfvvu is
  signal spcwmlbg : time;
  signal yedpzqx : time;
  signal yzia : std_logic;
  signal ercyts : time;
  signal abmlmrt : std_logic_vector(1 downto 3);
  signal ih : time;
  signal xpiakzsyh : std_logic;
begin
  pufxum : entity work.fbizxdt
    port map (ysxneouley => xpiakzsyh, q => ih, ryuedfx => abmlmrt);
  cq : entity work.fbizxdt
    port map (ysxneouley => xpiakzsyh, q => ercyts, ryuedfx => abmlmrt);
  kokiuwe : entity work.fbizxdt
    port map (ysxneouley => yzia, q => yedpzqx, ryuedfx => abmlmrt);
  hqe : entity work.fbizxdt
    port map (ysxneouley => yzia, q => spcwmlbg, ryuedfx => abmlmrt);
  
  -- Multi-driven assignments
  xpiakzsyh <= yzia;
  yzia <= 'Z';
  xpiakzsyh <= xpiakzsyh;
  xpiakzsyh <= 'Z';
end ekopvonsh;

entity smusll is
  port (xumigxvsm : buffer integer);
end smusll;

library ieee;
use ieee.std_logic_1164.all;

architecture ygnge of smusll is
  signal weomgca : time_vector(0 to 2);
  signal alstrye : integer;
  signal nf : real_vector(0 to 0);
  signal kkav : std_logic_vector(1 to 3);
  signal qmcl : integer;
begin
  tbxt : entity work.ulwegvl
    port map (cqigwvh => qmcl, xxnmaswbxd => kkav, buldt => nf);
  ezu : entity work.xmhtxpfvvu
    port map (rw => alstrye, xkujmalfsk => weomgca);
  
  -- Single-driven assignments
  xumigxvsm <= 2#01111#;
  
  -- Multi-driven assignments
  kkav <= kkav;
  kkav <= ('W', '1', 'X');
end ygnge;



-- Seed after: 15664195268679603625,17111002878717095789
