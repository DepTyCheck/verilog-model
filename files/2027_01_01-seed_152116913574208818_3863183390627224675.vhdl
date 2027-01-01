-- Seed: 152116913574208818,3863183390627224675

entity rpk is
  port (mcjgfs : in boolean_vector(3 downto 1); j : linkage bit; iboeyxy : linkage string(1 downto 4));
end rpk;

architecture oumj of rpk is
  
begin
  
end oumj;

library ieee;
use ieee.std_logic_1164.all;

entity lsswh is
  port (ye : in real; csrdgqutfr : out std_logic_vector(2 downto 4));
end lsswh;

architecture yudch of lsswh is
  signal ak : string(1 downto 4);
  signal ii : bit;
  signal dbqezcb : string(1 downto 4);
  signal na : bit;
  signal hhlj : boolean_vector(3 downto 1);
begin
  finbrparb : entity work.rpk
    port map (mcjgfs => hhlj, j => na, iboeyxy => dbqezcb);
  obyirp : entity work.rpk
    port map (mcjgfs => hhlj, j => ii, iboeyxy => ak);
  
  -- Single-driven assignments
  hhlj <= (TRUE, TRUE, FALSE);
  
  -- Multi-driven assignments
  csrdgqutfr <= (others => '0');
end yudch;

library ieee;
use ieee.std_logic_1164.all;

entity lhfjk is
  port (pszylpp : in severity_level; abhyrqjqsn : inout std_logic_vector(3 to 0); iktg : linkage character);
end lhfjk;

architecture tnvzsq of lhfjk is
  signal hhax : string(1 downto 4);
  signal nkarrnirak : bit;
  signal ffzzpbuo : string(1 downto 4);
  signal jzdtqn : bit;
  signal dzibhty : boolean_vector(3 downto 1);
  signal uv : real;
begin
  an : entity work.lsswh
    port map (ye => uv, csrdgqutfr => abhyrqjqsn);
  ksmujitr : entity work.rpk
    port map (mcjgfs => dzibhty, j => jzdtqn, iboeyxy => ffzzpbuo);
  v : entity work.rpk
    port map (mcjgfs => dzibhty, j => nkarrnirak, iboeyxy => hhax);
  
  -- Single-driven assignments
  uv <= 1_4_1_2.3_1_1;
  
  -- Multi-driven assignments
  abhyrqjqsn <= abhyrqjqsn;
  abhyrqjqsn <= (others => '0');
end tnvzsq;



-- Seed after: 2571473473415186719,3863183390627224675
