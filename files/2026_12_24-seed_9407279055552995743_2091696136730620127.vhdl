-- Seed: 9407279055552995743,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity t is
  port (inarf : inout std_logic);
end t;

architecture honzvs of t is
  
begin
  -- Multi-driven assignments
  inarf <= inarf;
  inarf <= '1';
  inarf <= 'L';
  inarf <= inarf;
end honzvs;

library ieee;
use ieee.std_logic_1164.all;

entity gbqttrx is
  port (pewb : inout character; usbvvqcgl : in real; uizwbocez : out std_logic);
end gbqttrx;

library ieee;
use ieee.std_logic_1164.all;

architecture jmuwk of gbqttrx is
  signal nasqqlzwc : std_logic;
  signal nmuznluk : std_logic;
  signal ccdjv : std_logic;
begin
  zsnwopljqs : entity work.t
    port map (inarf => ccdjv);
  vnac : entity work.t
    port map (inarf => nmuznluk);
  ppiuth : entity work.t
    port map (inarf => nasqqlzwc);
  
  -- Single-driven assignments
  pewb <= 'h';
  
  -- Multi-driven assignments
  ccdjv <= '0';
  nasqqlzwc <= uizwbocez;
  nasqqlzwc <= nmuznluk;
  nmuznluk <= ccdjv;
end jmuwk;

entity hqpnydbq is
  port (s : inout time; g : linkage integer_vector(1 downto 3); gnhd : linkage real; h : in real);
end hqpnydbq;

library ieee;
use ieee.std_logic_1164.all;

architecture lmhdw of hqpnydbq is
  signal vs : std_logic;
  signal j : std_logic;
begin
  rddzho : entity work.t
    port map (inarf => j);
  fbhsfhizk : entity work.t
    port map (inarf => vs);
  
  -- Single-driven assignments
  s <= s;
  
  -- Multi-driven assignments
  vs <= 'Z';
  j <= '-';
end lmhdw;

library ieee;
use ieee.std_logic_1164.all;

entity prpxxspnd is
  port (zjnpgof : buffer std_logic; jesvcqcj : in character; ld : in integer);
end prpxxspnd;

library ieee;
use ieee.std_logic_1164.all;

architecture ocyo of prpxxspnd is
  signal jlax : std_logic;
  signal gtpo : character;
  signal lpdclth : std_logic;
  signal acrwud : real;
  signal wrkid : character;
  signal wnsgcfj : real;
  signal snwlztshu : integer_vector(1 downto 3);
  signal wqvnnqbrod : time;
begin
  kqwtaddg : entity work.hqpnydbq
    port map (s => wqvnnqbrod, g => snwlztshu, gnhd => wnsgcfj, h => wnsgcfj);
  hyewu : entity work.gbqttrx
    port map (pewb => wrkid, usbvvqcgl => acrwud, uizwbocez => lpdclth);
  soqqppyv : entity work.gbqttrx
    port map (pewb => gtpo, usbvvqcgl => acrwud, uizwbocez => jlax);
  
  -- Single-driven assignments
  acrwud <= 16#E1E.B5B4#;
  
  -- Multi-driven assignments
  jlax <= '1';
end ocyo;



-- Seed after: 9230642560614384549,2091696136730620127
