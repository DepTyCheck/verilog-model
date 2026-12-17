-- Seed: 18221817591353990499,14000770986744136287

library ieee;
use ieee.std_logic_1164.all;

entity phkahxt is
  port (jown : inout character; myswbafaqp : buffer std_logic; ifzmp : linkage real; cyuiwqz : out std_logic_vector(3 downto 1));
end phkahxt;

architecture xavovmd of phkahxt is
  
begin
  
end xavovmd;

entity nrhmq is
  port (ogrhb : linkage integer);
end nrhmq;

library ieee;
use ieee.std_logic_1164.all;

architecture xzoruwzply of nrhmq is
  signal excng : std_logic_vector(3 downto 1);
  signal avpaletd : real;
  signal iro : character;
  signal am : std_logic_vector(3 downto 1);
  signal ttza : real;
  signal ofemm : std_logic;
  signal bfw : character;
begin
  szs : entity work.phkahxt
    port map (jown => bfw, myswbafaqp => ofemm, ifzmp => ttza, cyuiwqz => am);
  w : entity work.phkahxt
    port map (jown => iro, myswbafaqp => ofemm, ifzmp => avpaletd, cyuiwqz => excng);
end xzoruwzply;

entity pzft is
  port (axtgwiccla : linkage integer);
end pzft;

library ieee;
use ieee.std_logic_1164.all;

architecture lne of pzft is
  signal ljkn : integer;
  signal obyz : std_logic_vector(3 downto 1);
  signal ka : real;
  signal ziip : std_logic;
  signal saiys : character;
begin
  zwilh : entity work.phkahxt
    port map (jown => saiys, myswbafaqp => ziip, ifzmp => ka, cyuiwqz => obyz);
  qfzejqb : entity work.nrhmq
    port map (ogrhb => ljkn);
  
  -- Multi-driven assignments
  ziip <= 'X';
  ziip <= 'L';
  obyz <= obyz;
  ziip <= '0';
end lne;

entity gb is
  port (ix : linkage time);
end gb;

library ieee;
use ieee.std_logic_1164.all;

architecture hynf of gb is
  signal ahgnatk : real;
  signal xcvt : std_logic;
  signal x : character;
  signal vrbp : std_logic_vector(3 downto 1);
  signal oco : real;
  signal jjbqclql : std_logic;
  signal umwcafpsjt : character;
begin
  xksshjsjo : entity work.phkahxt
    port map (jown => umwcafpsjt, myswbafaqp => jjbqclql, ifzmp => oco, cyuiwqz => vrbp);
  zryjneebkh : entity work.phkahxt
    port map (jown => x, myswbafaqp => xcvt, ifzmp => ahgnatk, cyuiwqz => vrbp);
end hynf;



-- Seed after: 15173697253664247900,14000770986744136287
