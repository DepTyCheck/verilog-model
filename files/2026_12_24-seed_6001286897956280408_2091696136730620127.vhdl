-- Seed: 6001286897956280408,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity koauu is
  port (mcnsi : buffer std_logic_vector(4 to 4); bzbnox : out integer; c : out bit; jztvvzkwa : buffer integer);
end koauu;

architecture mpsforgjmo of koauu is
  
begin
  -- Single-driven assignments
  c <= c;
  
  -- Multi-driven assignments
  mcnsi <= mcnsi;
  mcnsi <= "L";
  mcnsi <= "H";
  mcnsi <= mcnsi;
end mpsforgjmo;

library ieee;
use ieee.std_logic_1164.all;

entity tn is
  port (tnlimz : inout integer; xyyiczm : linkage std_logic);
end tn;

library ieee;
use ieee.std_logic_1164.all;

architecture jr of tn is
  signal b : integer;
  signal dlapkam : bit;
  signal oaufbe : integer;
  signal cmvdsbison : std_logic_vector(4 to 4);
begin
  kvooeps : entity work.koauu
    port map (mcnsi => cmvdsbison, bzbnox => oaufbe, c => dlapkam, jztvvzkwa => b);
  
  -- Single-driven assignments
  tnlimz <= oaufbe;
  
  -- Multi-driven assignments
  cmvdsbison <= cmvdsbison;
  cmvdsbison <= (others => '-');
  cmvdsbison <= cmvdsbison;
  cmvdsbison <= "H";
end jr;

library ieee;
use ieee.std_logic_1164.all;

entity rtyvoq is
  port (hoilbvxyn : buffer std_logic);
end rtyvoq;

library ieee;
use ieee.std_logic_1164.all;

architecture tsyphotk of rtyvoq is
  signal kfcbw : integer;
  signal c : bit;
  signal lwwaygy : integer;
  signal epyez : integer;
  signal p : integer;
  signal yqc : bit;
  signal xrtvseqch : integer;
  signal g : std_logic_vector(4 to 4);
begin
  xrv : entity work.koauu
    port map (mcnsi => g, bzbnox => xrtvseqch, c => yqc, jztvvzkwa => p);
  kgsv : entity work.tn
    port map (tnlimz => epyez, xyyiczm => hoilbvxyn);
  pa : entity work.koauu
    port map (mcnsi => g, bzbnox => lwwaygy, c => c, jztvvzkwa => kfcbw);
  
  -- Multi-driven assignments
  hoilbvxyn <= hoilbvxyn;
  hoilbvxyn <= '0';
  hoilbvxyn <= 'W';
  g <= g;
end tsyphotk;



-- Seed after: 8407835238121175766,2091696136730620127
