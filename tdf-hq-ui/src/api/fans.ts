import { get, post, postForm, put, del } from './client';
import { saveArtistProfileMedia, type ArtistProfileMediaOptions } from './artistProfileMedia';
import type {
  ArtistProfileDTO,
  ArtistProfilePhotoDTO,
  ArtistReleaseDTO,
  ArtistProfilePhotoUpdate,
  ArtistProfileUpsert,
  FanProfileDTO,
  FanProfileUpdate,
  FanFollowDTO,
  ArtistRecommendationDTO,
  ArtistFansResponse,
  FanClubDTO,
  FanClubPostDTO,
  FanClubEventDTO,
  FanClubElectionDTO,
  FanClubCandidacyDTO,
  FanClubCreatePostReq,
  FanClubCreateEventReq,
  FanClubCreateElectionReq,
  FanClubCreateCandidacyReq,
  FanClubVoteReq,
  FanClubFeedItemDTO,
  FanClubMemoryDTO,
  FanClubMemoryReportDTO,
  FanClubCreateMemoryReq,
  FanClubMemoryReportReq,
  FanClubMemberProfileDTO,
  FanClubMemberProfileUpdate,
  FanClubInboxMessageDTO,
  FanClubInboxSendReq,
  FanClubInboxReplyReq,
  FanClubInboxStatusReq,
  ContentReactionReq,
  ReactionSummaryDTO,
  NotificationDTO,
  NotificationCountDTO,
  LeaderboardEntryDTO,
} from './types';
import type { SecurityGrantRevision } from './generated/client';

export interface SelfFanRoleRequest {
  reason: string;
  sourcePlatform: string;
  correlationId: string;
}

const read: (path: string) => unknown = get;
const send: (path: string, body: unknown) => unknown = post;
const update: (path: string, body: unknown) => unknown = put;
const remove: (path: string) => unknown = del;

const isUnsupportedNotificationEndpoint = (error: unknown): boolean => (
  typeof error === 'object'
  && error !== null
  && 'status' in error
  && (error as { status?: unknown }).status === 404
);

export const Fans = {
  listArtists: async () => (await read('/fans/artists')) as ArtistProfileDTO[],
  listPublicArtists: async () => (await read('/fans/artists')) as ArtistProfileDTO[],
  searchArtists: async (query?: { q?: string; genreId?: string }) => {
    const params = new URLSearchParams();
    if (query?.q) params.set('q', query.q);
    if (query?.genreId) params.set('genreId', query.genreId);
    const qs = params.toString();
    return (await read(`/artists/search${qs ? `?${qs}` : ''}`)) as ArtistProfileDTO[];
  },
  getPublicArtist: async (artistRef: number | string) =>
    (await read(`/artists/${encodeURIComponent(String(artistRef))}/public`)) as ArtistProfileDTO,
  getArtist: async (artistId: number) => (await read(`/fans/artists/${artistId}`)) as ArtistProfileDTO,
  getReleases: async (artistId: number, signal?: AbortSignal) => {
    if (!Number.isSafeInteger(artistId) || artistId <= 0) throw new RangeError('Invalid artist ID');
    return signal ? get<ArtistReleaseDTO[]>(`/fans/artists/${artistId}/releases`, { signal })
      : (await read(`/fans/artists/${artistId}/releases`)) as ArtistReleaseDTO[];
  },
  getArtistPhotos: async (artistId: number) => {
    if (!Number.isSafeInteger(artistId) || artistId <= 0) throw new RangeError('Invalid artist ID');
    return (await read(`/fans/artists/${artistId}/photos`)) as ArtistProfilePhotoDTO[];
  },
  getArtistFans: async (artistId: number, page = 1, pageSize = 5) =>
    (await read(`/fans/artists/${artistId}/fans?page=${page}&pageSize=${pageSize}`)) as ArtistFansResponse,
  getProfile: async () => (await read('/fans/me/profile')) as FanProfileDTO,
  requestMyFanRole: async (payload: SelfFanRoleRequest) =>
    (await send('/fans/me/role-request', payload)) as SecurityGrantRevision,
  updateProfile: async (payload: FanProfileUpdate) => (await update('/fans/me/profile', payload)) as FanProfileDTO,
  /** PROFILE-PHOTO-001: store a cropped photo and make it the profile photo. */
  uploadAvatar: async (photo: Blob) => {
    const form = new FormData();
    form.append('file', photo, 'profile-photo.jpg');
    return postForm<FanProfileDTO>('/fans/me/profile/avatar', form);
  },
  listFollows: async () => (await read('/fans/me/follows')) as FanFollowDTO[],
  listRecommendations: async (limit?: number) => {
    const qs = limit === undefined ? '' : `?limit=${limit}`;
    return (await read(`/fans/me/recommendations${qs}`)) as ArtistRecommendationDTO[];
  },
  follow: async (artistId: number) => (await send(`/fans/me/follows/${artistId}`, {})) as FanFollowDTO,
  unfollow: async (artistId: number) => {
    await remove(`/fans/me/follows/${artistId}`);
  },
  activateMyArtistProfile: async () =>
    (await send('/artists/me/activate', {})) as ArtistProfileDTO,
  getMyArtistProfile: async () => (await read('/fans/me/artist-profile')) as ArtistProfileDTO,
  updateMyArtistProfile: async (payload: ArtistProfileUpsert, options?: ArtistProfileMediaOptions) =>
    (await saveArtistProfileMedia(payload, prepared => put<ArtistProfileDTO>('/fans/me/artist-profile', prepared), options)),
  createMyArtistProfile: async (payload: ArtistProfileUpsert, options?: ArtistProfileMediaOptions) =>
    (await saveArtistProfileMedia(payload, prepared => post<ArtistProfileDTO>('/artists/me/profile', prepared), options)),
  updateMyArtistProfileAlias: async (payload: ArtistProfileUpsert, options?: ArtistProfileMediaOptions) =>
    (await saveArtistProfileMedia(payload, prepared => put<ArtistProfileDTO>('/artists/me/profile', prepared), options)),
  updateMyArtistPhoto: async (payload: ArtistProfilePhotoUpdate, options?: ArtistProfileMediaOptions) =>
    (await saveArtistProfileMedia(payload, prepared => post<ArtistProfileDTO>('/artists/me/photo', prepared), options)),

  // Fan Club
  getClub: async (artistId: number) => (await read(`/fans/clubs/${artistId}`)) as FanClubDTO,
  getClubEvents: async (artistId: number) => (await read(`/fans/clubs/${artistId}/events`)) as FanClubEventDTO[],
  listMyClubs: async () => (await read('/fans/me/clubs')) as FanClubDTO[],
  getMyClub: async (artistId: number) => (await read(`/fans/me/clubs/${artistId}`)) as FanClubDTO,
  listClubPosts: async (artistId: number) => (await read(`/fans/me/clubs/${artistId}/posts`)) as FanClubPostDTO[],
  createClubPost: async (artistId: number, payload: FanClubCreatePostReq) =>
    (await send(`/fans/me/clubs/${artistId}/posts`, payload)) as FanClubPostDTO,
  pinClubPost: async (artistId: number, postId: number) => {
    await send(`/fans/me/clubs/${artistId}/posts/${postId}/pin`, {});
  },
  unpinClubPost: async (artistId: number, postId: number) => {
    await send(`/fans/me/clubs/${artistId}/posts/${postId}/unpin`, {});
  },
  hideClubPost: async (artistId: number, postId: number) => {
    await send(`/fans/me/clubs/${artistId}/posts/${postId}/hide`, {});
  },
  unhideClubPost: async (artistId: number, postId: number) => {
    await send(`/fans/me/clubs/${artistId}/posts/${postId}/unhide`, {});
  },
  listClubEvents: async (artistId: number) => (await read(`/fans/me/clubs/${artistId}/events`)) as FanClubEventDTO[],
  createClubEvent: async (artistId: number, payload: FanClubCreateEventReq) =>
    (await send(`/fans/me/clubs/${artistId}/events`, payload)) as FanClubEventDTO,
  listClubElections: async (artistId: number) =>
    (await read(`/fans/me/clubs/${artistId}/elections`)) as FanClubElectionDTO[],
  createClubElection: async (artistId: number, payload: FanClubCreateElectionReq) =>
    (await send(`/fans/me/clubs/${artistId}/elections`, payload)) as FanClubElectionDTO,
  createCandidacy: async (artistId: number, electionId: number, payload: FanClubCreateCandidacyReq) =>
    (await send(`/fans/me/clubs/${artistId}/elections/${electionId}/candidacy`, payload)) as FanClubCandidacyDTO,
  castVote: async (artistId: number, electionId: number, payload: FanClubVoteReq) => {
    await send(`/fans/me/clubs/${artistId}/elections/${electionId}/vote`, payload);
  },

  // Fan Club Feed
  listClubFeed: async (artistId: number, sort?: string, period?: string) => {
    const params = new URLSearchParams();
    if (sort) params.set('sort', sort);
    if (period) params.set('period', period);
    const qs = params.toString();
    return (await read(`/fans/me/clubs/${artistId}/feed${qs ? `?${qs}` : ''}`)) as FanClubFeedItemDTO[];
  },

  // Fan Club Memories
  listClubMemories: async (artistId: number) =>
    (await read(`/fans/me/clubs/${artistId}/memories`)) as FanClubMemoryDTO[],
  createClubMemory: async (artistId: number, payload: FanClubCreateMemoryReq) =>
    (await send(`/fans/me/clubs/${artistId}/memories`, payload)) as FanClubMemoryDTO,
  hideClubMemory: async (artistId: number, memoryId: number) => {
    await send(`/fans/me/clubs/${artistId}/memories/${memoryId}/hide`, {});
  },
  unhideClubMemory: async (artistId: number, memoryId: number) => {
    await send(`/fans/me/clubs/${artistId}/memories/${memoryId}/unhide`, {});
  },
  deleteClubMemory: async (artistId: number, memoryId: number) => {
    await send(`/fans/me/clubs/${artistId}/memories/${memoryId}/delete`, {});
  },
  reportClubMemory: async (artistId: number, memoryId: number, payload: FanClubMemoryReportReq) =>
    (await send(`/fans/me/clubs/${artistId}/memories/${memoryId}/report`, payload)) as FanClubMemoryReportDTO,

  // Fan Club Member Profiles
  listClubMemberProfiles: async (artistId: number) =>
    (await read(`/fans/me/clubs/${artistId}/member-profiles`)) as FanClubMemberProfileDTO[],
  getMyClubMemberProfile: async (artistId: number) =>
    (await read(`/fans/me/clubs/${artistId}/member-profiles/me`)) as FanClubMemberProfileDTO,
  updateMyClubMemberProfile: async (artistId: number, payload: FanClubMemberProfileUpdate) =>
    (await update(`/fans/me/clubs/${artistId}/member-profiles/me`, payload)) as FanClubMemberProfileDTO,

  // Fan Club Inbox
  listClubInbox: async (artistId: number) =>
    (await read(`/fans/me/clubs/${artistId}/inbox`)) as FanClubInboxMessageDTO[],
  sendClubInboxMessage: async (artistId: number, payload: FanClubInboxSendReq) =>
    (await send(`/fans/me/clubs/${artistId}/inbox`, payload)) as FanClubInboxMessageDTO,
  getClubInboxMessage: async (artistId: number, messageId: number) =>
    (await read(`/fans/me/clubs/${artistId}/inbox/${messageId}`)) as FanClubInboxMessageDTO,
  replyClubInboxMessage: async (artistId: number, messageId: number, payload: FanClubInboxReplyReq) =>
    (await send(`/fans/me/clubs/${artistId}/inbox/${messageId}/reply`, payload)) as FanClubInboxMessageDTO,
  updateClubInboxStatus: async (artistId: number, messageId: number, payload: FanClubInboxStatusReq) =>
    (await send(`/fans/me/clubs/${artistId}/inbox/${messageId}/status`, payload)) as FanClubInboxMessageDTO,

  // Reactions
  reactToPost: async (artistId: number, postId: number, payload: ContentReactionReq) =>
    (await send(`/fans/me/clubs/${artistId}/posts/${postId}/react`, payload)) as ReactionSummaryDTO,
  reactToMemory: async (artistId: number, memoryId: number, payload: ContentReactionReq) =>
    (await send(`/fans/me/clubs/${artistId}/memories/${memoryId}/react`, payload)) as ReactionSummaryDTO,

  // Leaderboard & Spotlight
  getLeaderboard: async (artistId: number, period?: string) => {
    const leaderboardQuery = period ? `?period=${period}` : '';
    return (await read(`/fans/me/clubs/${artistId}/leaderboard${leaderboardQuery}`)) as LeaderboardEntryDTO[];
  },
  getSpotlight: async (artistId: number) =>
    (await read(`/fans/me/clubs/${artistId}/spotlight`)) as FanClubFeedItemDTO | null,

  // Discovery
  getDiscoveryFeed: async (limit?: number) => {
    const discoveryQuery = limit ? `?limit=${limit}` : '';
    return (await read(`/fans/discovery${discoveryQuery}`)) as FanClubFeedItemDTO[];
  },

  // Notifications
  getNotification: async (id: number) => (await read(`/fans/me/notifications/${id}`)) as NotificationDTO,
  listNotifications: async (unreadOnly?: boolean) => {
    const notificationsQuery = unreadOnly ? '?unreadOnly=true' : '';
    try {
      return (await read(`/fans/me/notifications${notificationsQuery}`)) as NotificationDTO[];
    } catch (error) {
      if (isUnsupportedNotificationEndpoint(error)) return [];
      throw error;
    }
  },
  getNotificationCount: async () => {
    try {
      return (await read('/fans/me/notifications/count')) as NotificationCountDTO;
    } catch (error) {
      if (isUnsupportedNotificationEndpoint(error)) return { ncUnread: 0 };
      throw error;
    }
  },
  markNotificationRead: async (notifId: number) => {
    await send(`/fans/me/notifications/${notifId}/read`, {});
  },
  markAllNotificationsRead: async () => {
    await send('/fans/me/notifications/read-all', {});
  },
};
