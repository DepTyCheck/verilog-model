-- Seed: 563195212498532590,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity tddu is
  port (qd : out integer; fopmjhvwlf : inout std_logic_vector(3 downto 3); ubtos : linkage time; xyfmlo : linkage real);
end tddu;

architecture lfyagyjsvk of tddu is
  
begin
  -- Single-driven assignments
  qd <= 4;
  
  -- Multi-driven assignments
  fopmjhvwlf <= "1";
  fopmjhvwlf <= (others => '-');
  fopmjhvwlf <= fopmjhvwlf;
end lfyagyjsvk;

library ieee;
use ieee.std_logic_1164.all;

entity amxsz is
  port (bpyqesw : buffer std_logic_vector(2 downto 4));
end amxsz;

library ieee;
use ieee.std_logic_1164.all;

architecture s of amxsz is
  signal gplqbtdje : real;
  signal nnysvwuces : time;
  signal qkjjrz : std_logic_vector(3 downto 3);
  signal qsbsutc : integer;
  signal cfgtuvnmwe : real;
  signal vnkdue : time;
  signal yfsudbwvme : std_logic_vector(3 downto 3);
  signal l : integer;
begin
  tq : entity work.tddu
    port map (qd => l, fopmjhvwlf => yfsudbwvme, ubtos => vnkdue, xyfmlo => cfgtuvnmwe);
  jvuoe : entity work.tddu
    port map (qd => qsbsutc, fopmjhvwlf => qkjjrz, ubtos => nnysvwuces, xyfmlo => gplqbtdje);
  
  -- Multi-driven assignments
  qkjjrz <= "X";
  bpyqesw <= "";
end s;

entity mykyx is
  port (z : inout bit; wubemk : out real; j : inout real; eogiuuxb : linkage integer);
end mykyx;

library ieee;
use ieee.std_logic_1164.all;

architecture wklezi of mykyx is
  signal ker : real;
  signal gnt : time;
  signal g : integer;
  signal aqlbtcmlia : real;
  signal ujz : time;
  signal nhxqobzaeq : std_logic_vector(3 downto 3);
  signal shcujwn : integer;
begin
  vdvqsvxxe : entity work.tddu
    port map (qd => shcujwn, fopmjhvwlf => nhxqobzaeq, ubtos => ujz, xyfmlo => aqlbtcmlia);
  cynzgzkdp : entity work.tddu
    port map (qd => g, fopmjhvwlf => nhxqobzaeq, ubtos => gnt, xyfmlo => ker);
  
  -- Single-driven assignments
  wubemk <= j;
  z <= '1';
  j <= j;
  
  -- Multi-driven assignments
  nhxqobzaeq <= nhxqobzaeq;
  nhxqobzaeq <= (others => '0');
  nhxqobzaeq <= nhxqobzaeq;
end wklezi;

library ieee;
use ieee.std_logic_1164.all;

entity ndrgn is
  port (hwcq : buffer std_logic; dfba : in time; tpek : inout time);
end ndrgn;

library ieee;
use ieee.std_logic_1164.all;

architecture wdj of ndrgn is
  signal zyipt : std_logic_vector(2 downto 4);
  signal kapf : integer;
  signal vhk : real;
  signal ynz : real;
  signal mrqrirvo : bit;
begin
  btnm : entity work.mykyx
    port map (z => mrqrirvo, wubemk => ynz, j => vhk, eogiuuxb => kapf);
  qnzres : entity work.amxsz
    port map (bpyqesw => zyipt);
  
  -- Single-driven assignments
  tpek <= tpek;
end wdj;



-- Seed after: 16830779849306795500,6550258720498920545
