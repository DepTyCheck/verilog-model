-- Seed: 10726191862567141905,17697310114287463407

entity kzmmlfur is
  port (tm : inout boolean_vector(2 downto 3));
end kzmmlfur;

architecture dsfv of kzmmlfur is
  
begin
  -- Single-driven assignments
  tm <= (others => TRUE);
end dsfv;

entity fomd is
  port (obhoz : linkage character; falnzlz : out string(5 downto 4); fuhixxm : inout real; iirzeixeth : linkage time);
end fomd;

architecture olandhpr of fomd is
  signal qbc : boolean_vector(2 downto 3);
begin
  t : entity work.kzmmlfur
    port map (tm => qbc);
  
  -- Single-driven assignments
  fuhixxm <= 21424.32020;
  falnzlz <= falnzlz;
end olandhpr;

library ieee;
use ieee.std_logic_1164.all;

entity ycepnfpsf is
  port (vfyupw : in std_logic; xsayxb : in real; umlkbebf : linkage std_logic_vector(3 downto 2); jvq : buffer boolean_vector(2 downto 2));
end ycepnfpsf;

architecture yvbfqo of ycepnfpsf is
  
begin
  -- Single-driven assignments
  jvq <= (others => FALSE);
end yvbfqo;

library ieee;
use ieee.std_logic_1164.all;

entity ecswbf is
  port (olbmt : linkage std_logic_vector(3 to 0));
end ecswbf;

architecture xpr of ecswbf is
  signal sd : boolean_vector(2 downto 3);
begin
  k : entity work.kzmmlfur
    port map (tm => sd);
end xpr;



-- Seed after: 17485604837285934569,17697310114287463407
