-- Seed: 436003171135757822,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity vnd is
  port (omd : in time; u : out std_logic);
end vnd;

architecture tyz of vnd is
  
begin
  -- Multi-driven assignments
  u <= 'L';
  u <= u;
  u <= u;
end tyz;

library ieee;
use ieee.std_logic_1164.all;

entity urcliiuw is
  port (sl : in std_logic);
end urcliiuw;

library ieee;
use ieee.std_logic_1164.all;

architecture dwbhwjdqf of urcliiuw is
  signal tedlwejbq : time;
  signal pfggr : std_logic;
  signal plhis : time;
  signal tmisxvr : time;
  signal rcmagelu : std_logic;
  signal muxk : time;
begin
  aijmc : entity work.vnd
    port map (omd => muxk, u => rcmagelu);
  baewrermw : entity work.vnd
    port map (omd => tmisxvr, u => rcmagelu);
  pafftdo : entity work.vnd
    port map (omd => plhis, u => pfggr);
  xzcuf : entity work.vnd
    port map (omd => tedlwejbq, u => rcmagelu);
  
  -- Single-driven assignments
  tmisxvr <= muxk;
  muxk <= tmisxvr;
  tedlwejbq <= 1 ps;
  plhis <= 1 ms;
  
  -- Multi-driven assignments
  rcmagelu <= rcmagelu;
  pfggr <= 'L';
end dwbhwjdqf;



-- Seed after: 1313375669755069323,2367547912866441307
