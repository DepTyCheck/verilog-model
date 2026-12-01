-- Seed: 11682150406334429633,11309814752796497745

library ieee;
use ieee.std_logic_1164.all;

entity ismeoudrer is
  port (tclmvtvcg : buffer std_logic_vector(1 downto 2); siweyzjr : out std_logic_vector(3 downto 0); rrfzt : out real);
end ismeoudrer;

architecture wpy of ismeoudrer is
  
begin
  -- Single-driven assignments
  rrfzt <= rrfzt;
end wpy;

entity k is
  port (sk : out real; jfvkx : buffer real; ohyvmwbqx : in time);
end k;

library ieee;
use ieee.std_logic_1164.all;

architecture kmypc of k is
  signal xthdvex : std_logic_vector(1 downto 2);
  signal eljnua : real;
  signal mmmtfyvtg : std_logic_vector(3 downto 0);
  signal vccp : std_logic_vector(1 downto 2);
begin
  vaanele : entity work.ismeoudrer
    port map (tclmvtvcg => vccp, siweyzjr => mmmtfyvtg, rrfzt => eljnua);
  rvsl : entity work.ismeoudrer
    port map (tclmvtvcg => xthdvex, siweyzjr => mmmtfyvtg, rrfzt => jfvkx);
  
  -- Single-driven assignments
  sk <= sk;
end kmypc;

entity lbg is
  port (x : inout time_vector(1 downto 3));
end lbg;

library ieee;
use ieee.std_logic_1164.all;

architecture fgrkbt of lbg is
  signal aksji : real;
  signal iqlaesnsp : std_logic_vector(3 downto 0);
  signal dnkcecy : std_logic_vector(1 downto 2);
  signal xznynadipl : real;
  signal htpob : std_logic_vector(1 downto 2);
  signal rcrmzzpvlu : real;
  signal zx : std_logic_vector(3 downto 0);
  signal scobpwqxe : std_logic_vector(1 downto 2);
begin
  pfwher : entity work.ismeoudrer
    port map (tclmvtvcg => scobpwqxe, siweyzjr => zx, rrfzt => rcrmzzpvlu);
  eiu : entity work.ismeoudrer
    port map (tclmvtvcg => htpob, siweyzjr => zx, rrfzt => xznynadipl);
  cmkxzey : entity work.ismeoudrer
    port map (tclmvtvcg => dnkcecy, siweyzjr => iqlaesnsp, rrfzt => aksji);
  
  -- Single-driven assignments
  x <= x;
  
  -- Multi-driven assignments
  dnkcecy <= (others => '0');
  zx <= "-HZ-";
end fgrkbt;

library ieee;
use ieee.std_logic_1164.all;

entity nfkd is
  port (zupvkcplc : buffer std_logic; vnwf : buffer std_logic_vector(3 to 1); rljkdo : out std_logic; fbjvz : in time);
end nfkd;

library ieee;
use ieee.std_logic_1164.all;

architecture pkcnkliqrq of nfkd is
  signal nat : real;
  signal wylceooso : std_logic_vector(1 downto 2);
  signal o : time_vector(1 downto 3);
  signal d : real;
  signal ydvoqki : real;
  signal xg : real;
  signal jslawlzcl : std_logic_vector(3 downto 0);
  signal qwnhq : std_logic_vector(1 downto 2);
begin
  wflad : entity work.ismeoudrer
    port map (tclmvtvcg => qwnhq, siweyzjr => jslawlzcl, rrfzt => xg);
  f : entity work.k
    port map (sk => ydvoqki, jfvkx => d, ohyvmwbqx => fbjvz);
  reeshkeioy : entity work.lbg
    port map (x => o);
  bnjpdylaj : entity work.ismeoudrer
    port map (tclmvtvcg => wylceooso, siweyzjr => jslawlzcl, rrfzt => nat);
  
  -- Multi-driven assignments
  rljkdo <= rljkdo;
  jslawlzcl <= ('Z', 'H', 'U', 'H');
  zupvkcplc <= '1';
end pkcnkliqrq;



-- Seed after: 11155037867330755241,11309814752796497745
