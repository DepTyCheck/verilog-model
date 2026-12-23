-- Seed: 5186893923645806853,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity qoswhkr is
  port (ouwx : in std_logic_vector(3 downto 2); iteeajzbzy : out time);
end qoswhkr;

architecture hjnow of qoswhkr is
  
begin
  
end hjnow;

library ieee;
use ieee.std_logic_1164.all;

entity q is
  port (ins : inout real; gfadergkjb : inout time_vector(4 downto 1); wnzbfbelze : linkage std_logic_vector(3 downto 4));
end q;

library ieee;
use ieee.std_logic_1164.all;

architecture xdzwfaapwn of q is
  signal lygjqlaldi : time;
  signal dwhceif : std_logic_vector(3 downto 2);
  signal n : time;
  signal kleddngxsu : std_logic_vector(3 downto 2);
  signal uqilxuw : time;
  signal ih : std_logic_vector(3 downto 2);
begin
  ckh : entity work.qoswhkr
    port map (ouwx => ih, iteeajzbzy => uqilxuw);
  suifq : entity work.qoswhkr
    port map (ouwx => kleddngxsu, iteeajzbzy => n);
  ektr : entity work.qoswhkr
    port map (ouwx => dwhceif, iteeajzbzy => lygjqlaldi);
  
  -- Multi-driven assignments
  kleddngxsu <= "X1";
  dwhceif <= ih;
  kleddngxsu <= ih;
end xdzwfaapwn;



-- Seed after: 14485508072902549001,4264563900916752515
