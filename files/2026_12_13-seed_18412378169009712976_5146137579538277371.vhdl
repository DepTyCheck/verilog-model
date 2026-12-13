-- Seed: 18412378169009712976,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity quartkzli is
  port (rpxrvkaxn : out std_logic_vector(0 to 3));
end quartkzli;

architecture rlavlzx of quartkzli is
  
begin
  
end rlavlzx;

entity cws is
  port (evny : out real);
end cws;

library ieee;
use ieee.std_logic_1164.all;

architecture yrir of cws is
  signal lvwjck : std_logic_vector(0 to 3);
  signal y : std_logic_vector(0 to 3);
begin
  edjydmlag : entity work.quartkzli
    port map (rpxrvkaxn => y);
  ns : entity work.quartkzli
    port map (rpxrvkaxn => lvwjck);
  xrpeyw : entity work.quartkzli
    port map (rpxrvkaxn => y);
  okytigcq : entity work.quartkzli
    port map (rpxrvkaxn => y);
  
  -- Single-driven assignments
  evny <= 4_4.2_2_0_3_3;
  
  -- Multi-driven assignments
  y <= y;
  y <= "0UL0";
  y <= ('-', '1', 'H', 'X');
  y <= y;
end yrir;

entity kxufpmqj is
  port (mxdzvn : inout bit_vector(3 downto 4); wwzrypg : inout integer; ejvuk : out real);
end kxufpmqj;

architecture uuztj of kxufpmqj is
  signal qgnzr : real;
  signal h : real;
begin
  jladdwnfr : entity work.cws
    port map (evny => h);
  rha : entity work.cws
    port map (evny => qgnzr);
  pgbexb : entity work.cws
    port map (evny => ejvuk);
end uuztj;



-- Seed after: 2722329987542629483,5146137579538277371
