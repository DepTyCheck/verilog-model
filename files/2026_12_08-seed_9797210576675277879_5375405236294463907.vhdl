-- Seed: 9797210576675277879,5375405236294463907

entity qsmfi is
  port (zr : buffer time_vector(2 to 0); r : inout time; ji : out real; dwthylja : linkage integer);
end qsmfi;

architecture jqqze of qsmfi is
  
begin
  -- Single-driven assignments
  ji <= ji;
  r <= 1 hr;
end jqqze;

library ieee;
use ieee.std_logic_1164.all;

entity kzmlavyxru is
  port (vpjxpxo : buffer std_logic; nvpspqjov : buffer std_logic; ag : buffer integer_vector(3 downto 0));
end kzmlavyxru;

architecture lwevx of kzmlavyxru is
  signal bjbaxznp : integer;
  signal oajirm : real;
  signal chypupuh : time;
  signal pjcin : time_vector(2 to 0);
  signal hpjr : integer;
  signal mvwtniih : real;
  signal z : time;
  signal isye : time_vector(2 to 0);
  signal xtmtzkrzbs : integer;
  signal kk : real;
  signal o : time;
  signal binjz : time_vector(2 to 0);
  signal swrmkbyo : integer;
  signal pidgohy : real;
  signal alvkwabxr : time;
  signal ylhpocb : time_vector(2 to 0);
begin
  vjpe : entity work.qsmfi
    port map (zr => ylhpocb, r => alvkwabxr, ji => pidgohy, dwthylja => swrmkbyo);
  eeycgwsciu : entity work.qsmfi
    port map (zr => binjz, r => o, ji => kk, dwthylja => xtmtzkrzbs);
  wrlkgwh : entity work.qsmfi
    port map (zr => isye, r => z, ji => mvwtniih, dwthylja => hpjr);
  nruwnw : entity work.qsmfi
    port map (zr => pjcin, r => chypupuh, ji => oajirm, dwthylja => bjbaxznp);
  
  -- Single-driven assignments
  ag <= (8#10#, 4_3_0_0, 1213, 2#1111#);
end lwevx;



-- Seed after: 10858108125602092323,5375405236294463907
