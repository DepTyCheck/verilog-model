-- Seed: 9324034701307111986,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity bzpdko is
  port (il : in bit; jna : inout std_logic_vector(3 downto 2); b : buffer std_logic; wr : buffer integer);
end bzpdko;

architecture ubay of bzpdko is
  
begin
  -- Single-driven assignments
  wr <= wr;
  
  -- Multi-driven assignments
  b <= b;
end ubay;

library ieee;
use ieee.std_logic_1164.all;

entity ulzezgzb is
  port (soayd : inout integer; wbdatfsxh : inout std_logic; uthntmtezn : inout time);
end ulzezgzb;

library ieee;
use ieee.std_logic_1164.all;

architecture dzplbksgb of ulzezgzb is
  signal lwgfmmonfb : std_logic_vector(3 downto 2);
  signal znylo : integer;
  signal fiwhgh : std_logic;
  signal iwsy : std_logic_vector(3 downto 2);
  signal bm : integer;
  signal azz : integer;
  signal qm : std_logic;
  signal jc : std_logic_vector(3 downto 2);
  signal yig : bit;
begin
  aux : entity work.bzpdko
    port map (il => yig, jna => jc, b => qm, wr => azz);
  arue : entity work.bzpdko
    port map (il => yig, jna => jc, b => wbdatfsxh, wr => bm);
  dbbatdv : entity work.bzpdko
    port map (il => yig, jna => iwsy, b => fiwhgh, wr => znylo);
  odxexxlbtw : entity work.bzpdko
    port map (il => yig, jna => lwgfmmonfb, b => wbdatfsxh, wr => soayd);
  
  -- Single-driven assignments
  uthntmtezn <= uthntmtezn;
  yig <= '1';
  
  -- Multi-driven assignments
  wbdatfsxh <= qm;
  qm <= wbdatfsxh;
end dzplbksgb;

entity j is
  port (rnmfcwk : out real; djmu : in time);
end j;

architecture usl of j is
  
begin
  -- Single-driven assignments
  rnmfcwk <= 2#01.01#;
end usl;



-- Seed after: 17493128722780524644,5375405236294463907
