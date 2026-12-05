-- Seed: 16090124858291154923,2367547912866441307

entity ffwohyomg is
  port (qqkdwruk : out integer; od : out integer);
end ffwohyomg;

architecture vxn of ffwohyomg is
  
begin
  
end vxn;

entity t is
  port (ojlwywm : linkage real; bnpdyxfosl : buffer real);
end t;

architecture giq of t is
  signal mzcgqr : integer;
  signal pnakkywotd : integer;
  signal nvjo : integer;
  signal jyvvizs : integer;
begin
  yciexglmuv : entity work.ffwohyomg
    port map (qqkdwruk => jyvvizs, od => nvjo);
  ylcktwxurt : entity work.ffwohyomg
    port map (qqkdwruk => pnakkywotd, od => mzcgqr);
  
  -- Single-driven assignments
  bnpdyxfosl <= 4.242;
end giq;

entity uwbdye is
  port (uip : out string(5 downto 1); umxymsxdvj : inout time_vector(0 downto 1));
end uwbdye;

architecture kiomvjfut of uwbdye is
  
begin
  -- Single-driven assignments
  uip <= "sapgi";
  umxymsxdvj <= (others => 0 ns);
end kiomvjfut;

library ieee;
use ieee.std_logic_1164.all;

entity lksai is
  port (jbqbonc : buffer std_logic);
end lksai;

architecture jjqfrqb of lksai is
  signal fknntt : time_vector(0 downto 1);
  signal sckfqfihih : string(5 downto 1);
  signal tpygvh : real;
  signal xaww : real;
  signal nbbqn : time_vector(0 downto 1);
  signal y : string(5 downto 1);
begin
  hvdzlviugw : entity work.uwbdye
    port map (uip => y, umxymsxdvj => nbbqn);
  aqvchpfehz : entity work.t
    port map (ojlwywm => xaww, bnpdyxfosl => tpygvh);
  jtqxrr : entity work.uwbdye
    port map (uip => sckfqfihih, umxymsxdvj => fknntt);
  
  -- Multi-driven assignments
  jbqbonc <= 'X';
  jbqbonc <= 'L';
  jbqbonc <= jbqbonc;
  jbqbonc <= '0';
end jjqfrqb;



-- Seed after: 11700698764388554809,2367547912866441307
