-- Seed: 10670783338667934218,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity whmlo is
  port (vplfrlnu : buffer time; iwrrwvjdep : inout std_logic);
end whmlo;

architecture zlyizy of whmlo is
  
begin
  -- Single-driven assignments
  vplfrlnu <= 1 hr;
  
  -- Multi-driven assignments
  iwrrwvjdep <= 'X';
  iwrrwvjdep <= iwrrwvjdep;
  iwrrwvjdep <= iwrrwvjdep;
end zlyizy;

library ieee;
use ieee.std_logic_1164.all;

entity wjktvcg is
  port (nrqk : buffer std_logic; mvdkbtifa : in boolean_vector(1 to 1); hsoyagtpn : inout integer);
end wjktvcg;

library ieee;
use ieee.std_logic_1164.all;

architecture apikt of wjktvcg is
  signal nhpjrnpkl : std_logic;
  signal ohv : time;
  signal ssbw : time;
  signal iorkzmmyam : std_logic;
  signal idwux : time;
begin
  icnb : entity work.whmlo
    port map (vplfrlnu => idwux, iwrrwvjdep => iorkzmmyam);
  b : entity work.whmlo
    port map (vplfrlnu => ssbw, iwrrwvjdep => nrqk);
  lafn : entity work.whmlo
    port map (vplfrlnu => ohv, iwrrwvjdep => nhpjrnpkl);
  
  -- Single-driven assignments
  hsoyagtpn <= 0_2;
  
  -- Multi-driven assignments
  nrqk <= 'L';
  nrqk <= iorkzmmyam;
  nrqk <= nrqk;
end apikt;

library ieee;
use ieee.std_logic_1164.all;

entity ijnkz is
  port (fbmmifvwb : buffer std_logic; nziauge : inout real; zggbhw : linkage time; tapbafvip : out real);
end ijnkz;

library ieee;
use ieee.std_logic_1164.all;

architecture ufdrlzo of ijnkz is
  signal uoljf : integer;
  signal m : integer;
  signal kf : boolean_vector(1 to 1);
  signal g : std_logic;
begin
  gisqx : entity work.wjktvcg
    port map (nrqk => g, mvdkbtifa => kf, hsoyagtpn => m);
  jvuylz : entity work.wjktvcg
    port map (nrqk => fbmmifvwb, mvdkbtifa => kf, hsoyagtpn => uoljf);
  
  -- Multi-driven assignments
  g <= 'U';
end ufdrlzo;

library ieee;
use ieee.std_logic_1164.all;

entity ttxijbz is
  port (rriiwvuf : inout std_logic; lmd : linkage bit_vector(2 downto 0));
end ttxijbz;

architecture moh of ttxijbz is
  signal vrjyl : time;
  signal qwipoein : time;
begin
  xiudkorxgz : entity work.whmlo
    port map (vplfrlnu => qwipoein, iwrrwvjdep => rriiwvuf);
  toymdb : entity work.whmlo
    port map (vplfrlnu => vrjyl, iwrrwvjdep => rriiwvuf);
end moh;



-- Seed after: 10880672435261088737,7483803100266808925
