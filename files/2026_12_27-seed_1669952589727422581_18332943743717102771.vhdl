-- Seed: 1669952589727422581,18332943743717102771

entity ggsfijo is
  port (foevn : buffer integer_vector(2 to 3); vlm : inout integer);
end ggsfijo;

architecture hv of ggsfijo is
  
begin
  -- Single-driven assignments
  foevn <= (16#6_2_7_D#, 0);
  vlm <= 2#00#;
end hv;

library ieee;
use ieee.std_logic_1164.all;

entity i is
  port (d : in std_logic_vector(4 downto 1); vjnzffkm : inout integer_vector(4 to 3); wliwj : in std_logic_vector(1 to 4));
end i;

architecture rm of i is
  signal inabrxtdl : integer;
  signal qgdv : integer_vector(2 to 3);
begin
  phputqwfef : entity work.ggsfijo
    port map (foevn => qgdv, vlm => inabrxtdl);
end rm;

entity qooab is
  port (qujgrrrd : buffer integer; vzrhhbcd : inout time_vector(3 downto 3); nhdduxknlv : inout boolean; egcfw : out bit);
end qooab;

library ieee;
use ieee.std_logic_1164.all;

architecture gsjot of qooab is
  signal qhi : std_logic_vector(1 to 4);
  signal lmkiiwpmq : integer_vector(4 to 3);
  signal cxtfnap : std_logic_vector(4 downto 1);
  signal qpwc : integer_vector(2 to 3);
begin
  uocgwq : entity work.ggsfijo
    port map (foevn => qpwc, vlm => qujgrrrd);
  ddqdfrfp : entity work.i
    port map (d => cxtfnap, vjnzffkm => lmkiiwpmq, wliwj => qhi);
  
  -- Single-driven assignments
  egcfw <= '0';
  vzrhhbcd <= vzrhhbcd;
  nhdduxknlv <= nhdduxknlv;
end gsjot;



-- Seed after: 17615497476543753578,18332943743717102771
