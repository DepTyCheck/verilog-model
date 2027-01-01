-- Seed: 11173302509691790571,3863183390627224675

entity xnj is
  port (lzu : linkage real; zgquqyhouy : inout character);
end xnj;

architecture bgfzk of xnj is
  
begin
  
end bgfzk;

entity llcki is
  port (uqo : in time; xamk : buffer boolean_vector(2 downto 3));
end llcki;

architecture shfyfzgm of llcki is
  signal ewhgwcp : character;
  signal qpywhaj : real;
begin
  w : entity work.xnj
    port map (lzu => qpywhaj, zgquqyhouy => ewhgwcp);
  
  -- Single-driven assignments
  xamk <= (others => TRUE);
end shfyfzgm;

entity vwmabwkgpd is
  port (odgsjk : out time; vs : in time_vector(2 to 1); aimycfqtb : in integer);
end vwmabwkgpd;

architecture zoqm of vwmabwkgpd is
  signal aaenihzk : character;
  signal s : real;
  signal ye : character;
  signal deaarccl : real;
begin
  cqopvus : entity work.xnj
    port map (lzu => deaarccl, zgquqyhouy => ye);
  znuul : entity work.xnj
    port map (lzu => s, zgquqyhouy => aaenihzk);
  
  -- Single-driven assignments
  odgsjk <= odgsjk;
end zoqm;

entity aexu is
  port (xekbs : out time);
end aexu;

architecture htvpnnsp of aexu is
  signal zeuvjhprh : integer;
  signal f : time;
  signal hd : character;
  signal ukdn : real;
  signal xcln : boolean_vector(2 downto 3);
  signal hebqrrs : integer;
  signal eotz : time_vector(2 to 1);
  signal rrsazjluy : time;
begin
  mxdnhrdyk : entity work.vwmabwkgpd
    port map (odgsjk => rrsazjluy, vs => eotz, aimycfqtb => hebqrrs);
  yn : entity work.llcki
    port map (uqo => xekbs, xamk => xcln);
  wgqat : entity work.xnj
    port map (lzu => ukdn, zgquqyhouy => hd);
  acenw : entity work.vwmabwkgpd
    port map (odgsjk => f, vs => eotz, aimycfqtb => zeuvjhprh);
  
  -- Single-driven assignments
  zeuvjhprh <= 8#4_2_6_3#;
  hebqrrs <= 1_4;
  xekbs <= rrsazjluy;
  eotz <= eotz;
end htvpnnsp;



-- Seed after: 6758024569272863176,3863183390627224675
