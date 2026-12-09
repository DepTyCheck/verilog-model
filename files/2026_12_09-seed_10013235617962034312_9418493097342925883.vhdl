-- Seed: 10013235617962034312,9418493097342925883

entity a is
  port (exzv : inout time; nfzozwgkc : linkage time);
end a;

architecture i of a is
  
begin
  -- Single-driven assignments
  exzv <= exzv;
end i;

library ieee;
use ieee.std_logic_1164.all;

entity nm is
  port (oorreuac : inout std_logic_vector(2 downto 1); bsmj : inout std_logic_vector(4 downto 0); ylct : out integer_vector(4 to 2));
end nm;

architecture lalltfqahj of nm is
  
begin
  -- Single-driven assignments
  ylct <= (others => 0);
  
  -- Multi-driven assignments
  oorreuac <= oorreuac;
  bsmj <= bsmj;
  oorreuac <= ('-', 'U');
  bsmj <= bsmj;
end lalltfqahj;

entity nf is
  port (cbkxincwh : in time);
end nf;

library ieee;
use ieee.std_logic_1164.all;

architecture mpjm of nf is
  signal tg : time;
  signal tmtyp : time;
  signal o : time;
  signal mevpw : time;
  signal tdadeyguob : time;
  signal mluntfucw : time;
  signal klznvp : integer_vector(4 to 2);
  signal gi : std_logic_vector(4 downto 0);
  signal l : std_logic_vector(2 downto 1);
begin
  vtyd : entity work.nm
    port map (oorreuac => l, bsmj => gi, ylct => klznvp);
  mftwu : entity work.a
    port map (exzv => mluntfucw, nfzozwgkc => tdadeyguob);
  tb : entity work.a
    port map (exzv => mevpw, nfzozwgkc => o);
  xkadkc : entity work.a
    port map (exzv => tmtyp, nfzozwgkc => tg);
  
  -- Multi-driven assignments
  l <= l;
  gi <= "W11XU";
end mpjm;



-- Seed after: 11318670852899728613,9418493097342925883
