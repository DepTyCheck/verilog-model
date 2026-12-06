-- Seed: 7966697080099733892,15332573895350793837

entity kyhk is
  port (ccmmxzoku : in time);
end kyhk;

architecture lofw of kyhk is
  
begin
  
end lofw;

entity qgxkxer is
  port (edltpbrqbt : inout time);
end qgxkxer;

architecture x of qgxkxer is
  
begin
  ls : entity work.kyhk
    port map (ccmmxzoku => edltpbrqbt);
  
  -- Single-driven assignments
  edltpbrqbt <= 2#0_0_0_1# ps;
end x;

entity eupdfdig is
  port (yexef : in integer);
end eupdfdig;

architecture ypkztjc of eupdfdig is
  signal cksgxw : time;
  signal xsbw : time;
begin
  btyku : entity work.kyhk
    port map (ccmmxzoku => xsbw);
  h : entity work.kyhk
    port map (ccmmxzoku => cksgxw);
  vcnha : entity work.kyhk
    port map (ccmmxzoku => xsbw);
  
  -- Single-driven assignments
  cksgxw <= 4.4443 ms;
  xsbw <= 1 hr;
end ypkztjc;

entity cfxaque is
  port (evzwbqmz : inout integer; iuors : in severity_level; jyv : linkage integer; tcxji : in severity_level);
end cfxaque;

architecture ffvodf of cfxaque is
  signal iex : time;
begin
  vfju : entity work.kyhk
    port map (ccmmxzoku => iex);
  nzy : entity work.kyhk
    port map (ccmmxzoku => iex);
  
  -- Single-driven assignments
  evzwbqmz <= 1_0;
  iex <= 16#3# ps;
end ffvodf;



-- Seed after: 2150233006841130860,15332573895350793837
