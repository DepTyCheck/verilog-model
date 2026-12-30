-- Seed: 6183932691730021350,10066901863146277547

entity boqk is
  port (csj : in integer);
end boqk;

architecture es of boqk is
  
begin
  
end es;

entity wxuzadyb is
  port (kvjqfme : buffer time; zmupodocxy : out time);
end wxuzadyb;

architecture ltjpwzqx of wxuzadyb is
  signal qlykqz : integer;
  signal wayum : integer;
begin
  lkh : entity work.boqk
    port map (csj => wayum);
  fvjcalmvqf : entity work.boqk
    port map (csj => wayum);
  kaigwrjz : entity work.boqk
    port map (csj => qlykqz);
  
  -- Single-driven assignments
  kvjqfme <= zmupodocxy;
  wayum <= 8#671#;
  zmupodocxy <= 40 ns;
end ltjpwzqx;

entity gkwpvuvkc is
  port (ivdxn : inout real);
end gkwpvuvkc;

architecture i of gkwpvuvkc is
  signal oqgkiui : integer;
  signal gbzxlneeeo : time;
  signal lrelgpvop : time;
begin
  nxxpfbs : entity work.wxuzadyb
    port map (kvjqfme => lrelgpvop, zmupodocxy => gbzxlneeeo);
  bfhf : entity work.boqk
    port map (csj => oqgkiui);
  
  -- Single-driven assignments
  oqgkiui <= 033;
end i;

library ieee;
use ieee.std_logic_1164.all;

entity kvluslf is
  port (vz : inout std_logic);
end kvluslf;

architecture cqugvwzhq of kvluslf is
  signal z : time;
  signal gopwwizqmj : time;
  signal xaafdkqig : integer;
begin
  ahp : entity work.boqk
    port map (csj => xaafdkqig);
  fa : entity work.boqk
    port map (csj => xaafdkqig);
  rod : entity work.wxuzadyb
    port map (kvjqfme => gopwwizqmj, zmupodocxy => z);
end cqugvwzhq;



-- Seed after: 8480473780412774815,10066901863146277547
