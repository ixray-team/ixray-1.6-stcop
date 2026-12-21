
#include "stdafx.h"
#include "NET_Common.h"

//------------------------------------------------------------------------------

#pragma pack( push )
#pragma pack( 1 )
struct MultipacketHeader
{
    u8  tag;
    u16 unpacked_size;
};
#pragma pack( pop )

//------------------------------------------------------------------------------

static NET_Compressor   Compressor;
static const unsigned   MaxMultipacketSize          = 32768;

XRNETSERVER_API int     psNET_GuaranteedPacketMode  = NET_GUARANTEEDPACKET_DEFAULT;

MultipacketSender::MultipacketSender()
{
}

void MultipacketSender::SendPacket( const void* packet_data, u32 packet_sz, u32 flags, u32 timeout )
{
    _buf_cs.Enter();
	
    Buffer* buf = &_buf;

    switch( psNET_GuaranteedPacketMode )
    {
        case NET_GUARANTEEDPACKET_IGNORE :
        {
            flags &= ~DPNSEND_GUARANTEED;
        }   break;

        case NET_GUARANTEEDPACKET_SEPARATE :
        {
            if( flags & DPNSEND_GUARANTEED )
                buf = &_gbuf;
        }   break;
    }
        
    u32 old_flags = (buf->last_flags) & (~DPNSEND_IMMEDIATELLY);
    u32 new_flags = flags & (~DPNSEND_IMMEDIATELLY);

    if(     (buf->buffer.B.data.size() + packet_sz + sizeof(u16) >= NET_PacketSizeLimit)
        ||  (old_flags != new_flags)
        ||  (flags & DPNSEND_IMMEDIATELLY)
      )
    {
        _FlushSendBuffer( timeout, buf );
    }

    buf->buffer.w_u16( (u16)packet_sz );
    buf->buffer.w( packet_data, packet_sz );
    buf->last_flags = flags;
        
    if( flags & DPNSEND_IMMEDIATELLY )
        _FlushSendBuffer( timeout, buf );
    
    _buf_cs.Leave();
}

//------------------------------------------------------------------------------

void MultipacketSender::FlushSendBuffer( u32 timeout )
{
    _buf_cs.Enter();
    
    _FlushSendBuffer( timeout, &_buf );
    _FlushSendBuffer( timeout, &_gbuf );
    
    _buf_cs.Leave();
}

//------------------------------------------------------------------------------

void MultipacketSender::_FlushSendBuffer( u32 timeout, Buffer* buf )
{
    // expected to be called between '_buf_cs' enter/leave
    if( buf->buffer.B.data.size() )
    {
        // compress data

        unsigned            comp_sz     = Compressor.compressed_size( buf->buffer.B.data.size() );        
        u8                  packet_data[MaxMultipacketSize];
        MultipacketHeader*  header      = (MultipacketHeader*)packet_data;

        R_ASSERT(comp_sz < sizeof(packet_data)-sizeof(MultipacketHeader));
        R_ASSERT(comp_sz < 65535);

        comp_sz = Compressor.Compress( packet_data+sizeof(MultipacketHeader), sizeof(packet_data)-sizeof(MultipacketHeader), 
                                       buf->buffer.B.data.data(), buf->buffer.B.data.size() 
                                     );

        header->tag             = NET_TAG_MERGED;
        header->unpacked_size   = (u16)buf->buffer.B.data.size();
		
        // dump/log if needed

        #if NET_LOG_PACKETS
        Msg( "#send %smulti-packet %u    flags= %08X", 
             (buf->last_flags & DPNSEND_IMMEDIATELLY)?"IMMEDIATE ":"",
             buf->buffer.B.data.size(), buf->last_flags 
           );
        #endif // NET_LOG_PACKETS

	    if( strstr( Core.Params,"-dump_traffic") ) 
        {
            static bool first_time  = true;
			FILE*       dump        = fopen( "raw-out-traffic.bins", (first_time)?"wb":"ab" );

            if( first_time )
            {
                fwrite( "BINS", 4, 1, dump );
                first_time = false;
            }

            u16 sz = u16(buf->buffer.B.data.size());
            
            fwrite( &sz, sizeof(u16), 1, dump );
            fwrite( buf->buffer.B.data.data(), buf->buffer.B.data.size(), 1, dump );
			fclose( dump );
        }
		
        // do send
        
        _SendTo_LL( packet_data, comp_sz+sizeof(MultipacketHeader), buf->last_flags, timeout );
        buf->buffer.B.data.clear();        
    } // if buffer not empty
}

//------------------------------------------------------------------------------

void MultipacketReciever::RecievePacket( const void* packet_data, u32 packet_sz, u32 param )
{
    if (packet_data == nullptr || packet_sz <= sizeof(MultipacketHeader))
    {
        return;
    }

    const MultipacketHeader*  header = (const MultipacketHeader*)packet_data;
    u8 data[MaxMultipacketSize];

    if ( header->tag != NET_TAG_MERGED  &&  header->tag != NET_TAG_NONMERGED )
       return;

    const u32 unpacked_size = Compressor.Decompress( data, sizeof(data),
                           (u8*)packet_data+sizeof(MultipacketHeader), packet_sz-sizeof(MultipacketHeader)
                         );

    if (unpacked_size == 0 || unpacked_size != header->unpacked_size)
    {
        Msg("! Malformed net packet dropped: size %u, unpacked %u, expected %u", packet_sz, unpacked_size, u32(header->unpacked_size));
        return;
    }

    #if NET_LOG_PACKETS
    Msg( "#receive multi-packet %u", packet_sz );
    #endif

    if( strstr( Core.Params,"-dump_traffic") ) 
    {
        static bool first_time  = true;
		FILE*       dump        = fopen( "raw-in-traffic.bins", (first_time)?"wb":"ab" );

        if( first_time )
        {
            fwrite( "BINS", 4, 1, dump );
            first_time = false;
        }

        u16 sz = (u16)unpacked_size;
        
        fwrite( &sz, sizeof(u16), 1, dump );
        fwrite( data, unpacked_size, 1, dump );
		fclose( dump );
    }


    bool    is_multi_packet = header->tag == NET_TAG_MERGED;
    u32     processed_sz    = 0;
    u8*     dat             = data;

    while (processed_sz < unpacked_size)
    {
        u32 size = unpacked_size;

        if (is_multi_packet)
        {
            const u32 remaining = unpacked_size - processed_sz;
            u16 sub_size = 0;
            if (remaining >= sizeof(sub_size))
            {
                CopyMemory(&sub_size, dat, sizeof(sub_size));
            }

            // Each packet starts with a u16 message type and must fit in the rest of the data.
            if (sub_size < sizeof(u16) || sub_size > remaining - sizeof(sub_size))
            {
                Msg("! Malformed net packet dropped: sub-packet size %u, remaining %u", u32(sub_size), remaining);
                return;
            }

            size = sub_size;
            dat += sizeof(sub_size);
        }

        #if NET_LOG_PACKETS
        Msg( "  packet %u", size );
        #endif
		        
		_Recieve( dat, size, param );

        dat          += size;
        processed_sz += size + ((is_multi_packet) ? sizeof(u16) : 0);
    }
}

void XRNETSERVER_API DumpNetCompressorStats(bool brief)
{
	Compressor.DumpStats(brief);
}
