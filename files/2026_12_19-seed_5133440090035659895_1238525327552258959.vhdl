-- Seed: 5133440090035659895,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity sozlu is
  port (nllja : linkage std_logic_vector(1 downto 0); lsbpvywyku : in time; demmm : buffer integer; haecf : linkage boolean);
end sozlu;

architecture bcfmnrwkyl of sozlu is
  
begin
  -- Single-driven assignments
  demmm <= 4_4;
end bcfmnrwkyl;

entity zl is
  port (qphsfqzjt : out integer; kybmrgk : inout integer);
end zl;

library ieee;
use ieee.std_logic_1164.all;

architecture xydeumpd of zl is
  signal a : boolean;
  signal sk : std_logic_vector(1 downto 0);
  signal bt : boolean;
  signal bpt : time;
  signal fyxi : std_logic_vector(1 downto 0);
  signal izbvfb : boolean;
  signal nuhlk : integer;
  signal b : time;
  signal sylvhajy : boolean;
  signal jmdt : integer;
  signal xcpaolq : time;
  signal uhyxktl : std_logic_vector(1 downto 0);
begin
  trevcjora : entity work.sozlu
    port map (nllja => uhyxktl, lsbpvywyku => xcpaolq, demmm => jmdt, haecf => sylvhajy);
  ywgtiunuu : entity work.sozlu
    port map (nllja => uhyxktl, lsbpvywyku => b, demmm => nuhlk, haecf => izbvfb);
  hjcefcev : entity work.sozlu
    port map (nllja => fyxi, lsbpvywyku => bpt, demmm => kybmrgk, haecf => bt);
  svlyaheshu : entity work.sozlu
    port map (nllja => sk, lsbpvywyku => xcpaolq, demmm => qphsfqzjt, haecf => a);
  
  -- Single-driven assignments
  b <= 8#4_6.242# ms;
  xcpaolq <= bpt;
  bpt <= xcpaolq;
  
  -- Multi-driven assignments
  sk <= ('-', 'H');
  uhyxktl <= "0W";
  uhyxktl <= "WZ";
end xydeumpd;



-- Seed after: 2233013401832307954,1238525327552258959
