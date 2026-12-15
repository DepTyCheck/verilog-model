-- Seed: 17224206463427692699,5055548114047852695

entity lzkfofjh is
  port (k : out real_vector(3 to 3); sbvpnx : inout boolean; hmnnikxuq : linkage time);
end lzkfofjh;

architecture uy of lzkfofjh is
  
begin
  -- Single-driven assignments
  sbvpnx <= FALSE;
  k <= k;
end uy;

entity kqyur is
  port (cevuox : buffer boolean);
end kqyur;

architecture ier of kqyur is
  signal tvgownmj : time;
  signal hxivvds : real_vector(3 to 3);
  signal tjgx : time;
  signal hisnkjrm : boolean;
  signal ozxvnxm : real_vector(3 to 3);
  signal wruuh : time;
  signal uti : boolean;
  signal ruhraxwhgb : real_vector(3 to 3);
begin
  ugwdsbe : entity work.lzkfofjh
    port map (k => ruhraxwhgb, sbvpnx => uti, hmnnikxuq => wruuh);
  bs : entity work.lzkfofjh
    port map (k => ozxvnxm, sbvpnx => hisnkjrm, hmnnikxuq => tjgx);
  tyzu : entity work.lzkfofjh
    port map (k => hxivvds, sbvpnx => cevuox, hmnnikxuq => tvgownmj);
end ier;

entity arkcy is
  port (ag : inout real_vector(1 downto 4));
end arkcy;

architecture aiskrhiuj of arkcy is
  signal k : boolean;
  signal daimlthrmk : time;
  signal lfiyuy : boolean;
  signal zltbyid : real_vector(3 to 3);
begin
  kpb : entity work.lzkfofjh
    port map (k => zltbyid, sbvpnx => lfiyuy, hmnnikxuq => daimlthrmk);
  af : entity work.kqyur
    port map (cevuox => k);
  
  -- Single-driven assignments
  ag <= ag;
end aiskrhiuj;



-- Seed after: 15670925536711537288,5055548114047852695
